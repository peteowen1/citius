#' Default cross-event transfer pairs for athletics
#'
#' Returns the bidirectional `(src_event_id, event_id)` pairs validated
#' out-of-sample on 2024-2026 athletics holdout data (`100m <-> 200m`,
#' `400m <-> 800m`, `1500m <-> 5000m`, `5000m <-> 10000m <-> Half Marathon <->
#' Marathon`, `Indoor <-> Outdoor` sprints and hurdles, plus optional extended
#' adjacent track and road neighbours).
#'
#' @param extended Logical; when `TRUE` (default), includes adjacent track and
#'   road pairs (`200m <-> 400m`, `800m <-> 1500m`, `3000m <-> 1500m/5000m`,
#'   `10km Road <-> 10000m/Half Marathon`) alongside the core pairs.
#' @return A `data.table` with columns `src_event_id`, `event_id`, and `group`.
#' @seealso [fit_cross_event_transfer()], [apply_cross_event_prior()]
#' @export
default_cross_event_pairs <- function(extended = TRUE) {
  mk <- function(a, b, grp, sexes = c("M", "W")) {
    rows <- lapply(sexes, function(sx) {
      ea <- paste0("AT-", a, "-", sx)
      eb <- paste0("AT-", b, "-", sx)
      data.table::data.table(
        src_event_id = c(ea, eb),
        event_id     = c(eb, ea),
        group        = grp
      )
    })
    data.table::rbindlist(rows)
  }

  core <- data.table::rbindlist(list(
    mk("100Metres", "200Metres", "100m<->200m"),
    mk("400Metres", "800Metres", "400m<->800m"),
    mk("1500Metres", "5000Metres", "1500m<->5000m"),
    mk("5000Metres", "10000Metres", "5k<->10k<->HM<->Mar"),
    mk("5000Metres", "HalfMarathon", "5k<->10k<->HM<->Mar"),
    mk("10000Metres", "HalfMarathon", "5k<->10k<->HM<->Mar"),
    mk("10000Metres", "Marathon", "5k<->10k<->HM<->Mar"),
    mk("HalfMarathon", "Marathon", "5k<->10k<->HM<->Mar"),
    mk("60Metres", "100Metres", "Indoor<->Outdoor"),
    data.table::data.table(
      src_event_id = c("AT-60MetresHurdles-M", "AT-110MetresHurdles-M",
                       "AT-60MetresHurdles-W", "AT-100MetresHurdles-W"),
      event_id     = c("AT-110MetresHurdles-M", "AT-60MetresHurdles-M",
                       "AT-100MetresHurdles-W", "AT-60MetresHurdles-W"),
      group        = "Indoor<->Outdoor"
    )
  ))
  if (!isTRUE(extended)) return(core[])

  ext <- data.table::rbindlist(list(
    mk("200Metres", "400Metres", "Extended"),
    mk("800Metres", "1500Metres", "Extended"),
    mk("3000Metres", "1500Metres", "Extended"),
    mk("3000Metres", "5000Metres", "Extended"),
    mk("10KilometresRoad", "10000Metres", "Extended"),
    mk("10KilometresRoad", "HalfMarathon", "Extended")
  ))
  data.table::rbindlist(list(core, ext))[]
}


#' Fit cross-event Empirical-Bayes transfer regressions
#'
#' Estimates per-pair linear transfer regressions
#' \deqn{\theta_{\text{target}} = \alpha + \beta \theta_{\text{source}} + \varepsilon, \quad \text{Var}(\varepsilon) = \tau^2}
#' between related events from an [estimate_ability()] table. Unlike simple
#' offset shifts (`delta = mean(y - x)`), fitting both intercept and slope
#' accounts for differences in event spread across distances (e.g., 100m vs
#' 200m, 1500m vs 5000m, 60m indoor vs 100m outdoor), and estimating residual
#' variance `tau2` enables conjugate Empirical-Bayes shrinkage for thin-record
#' athletes (`n < 5`) and debutants (`n = 0`).
#'
#' Strictly zero-leakage usage: fit this table only on historical training data
#' strictly prior to any evaluation window, then freeze it and pass it to
#' [apply_cross_event_prior()].
#'
#' @param ability An [estimate_ability()] table covering source and target
#'   events. Requires `athlete_id`, `event_id`, `ability`, `ability_raw`,
#'   `sigma`, `sigma_between`, and `w_total`.
#' @param pairs A table of candidate pairs with columns `src_event_id` and
#'   `event_id` (optionally `group`). Defaults to [default_cross_event_pairs()].
#' @param min_athletes Minimum athletes rated in both events for a pair to be
#'   retained.
#' @param min_r Minimum positive Pearson correlation required to retain a pair.
#' @param min_tau2_frac Floor on `tau2` as a fraction of target
#'   `sigma_between^2` (default `0.05`), preventing degenerate transfer weights.
#' @return A `data.table` of fitted transfer parameters (`src_event_id`,
#'   `event_id`, `group`, `n_athletes`, `alpha`, `beta`, `r`, `r2`, `tau2`,
#'   `prior_mu`, `sigma_between`, `sigma_within`).
#' @seealso [default_cross_event_pairs()], [apply_cross_event_prior()]
#' @export
fit_cross_event_transfer <- function(ability,
                                     pairs = default_cross_event_pairs(),
                                     min_athletes = 50L,
                                     min_r = 0.25,
                                     min_tau2_frac = 0.05) {
  ab <- data.table::as.data.table(ability)
  req <- c("athlete_id", "event_id", "ability", "ability_raw", "sigma", "w_total")
  miss <- setdiff(req, names(ab))
  if (length(miss)) {
    cli::cli_abort("{.arg ability} is missing required column{?s}: {.field {miss}}.")
  }
  pr <- data.table::as.data.table(pairs)
  if (!all(c("src_event_id", "event_id") %in% names(pr))) {
    cli::cli_abort("{.arg pairs} must have columns {.field src_event_id} and {.field event_id}.")
  }
  if (!"group" %in% names(pr)) pr <- data.table::copy(pr)[, group := "custom"]

  empty <- data.table::data.table(
    src_event_id = character(), event_id = character(), group = character(),
    n_athletes = integer(), alpha = numeric(), beta = numeric(),
    r = numeric(), r2 = numeric(), tau2 = numeric(),
    prior_mu = numeric(), sigma_between = numeric(), sigma_within = numeric()
  )
  if (!nrow(ab) || !nrow(pr)) return(empty)

  ab <- ab[is.finite(ability) & is.finite(ability_raw) & is.finite(w_total) & w_total > 0]
  if (!nrow(ab)) return(empty)

  ev_meta <- ab[, .(
    prior_mu = if ("prior_mu" %in% names(ab) && any(is.finite(prior_mu))) {
      stats::median(prior_mu[is.finite(prior_mu)])
    } else mean(ability_raw),
    sigma_between = if ("sigma_between" %in% names(ab) && any(is.finite(sigma_between))) {
      stats::median(sigma_between[is.finite(sigma_between)])
    } else stats::sd(ability_raw),
    sigma_within = stats::median(sigma[is.finite(sigma) & sigma > 0])
  ), by = event_id]

  ab_key <- ab[, .(athlete_id = as.character(athlete_id), event_id,
                   x_eb = ability, y_raw = ability_raw, w_total, sigma)]
  data.table::setkey(ab_key, event_id, athlete_id)

  rows <- vector("list", nrow(pr))
  for (i in seq_len(nrow(pr))) {
    sv <- pr$src_event_id[i]
    tv <- pr$event_id[i]
    if (identical(sv, tv)) next
    src_dt <- ab_key[.(sv), .(athlete_id, x = x_eb), nomatch = 0L]
    tgt_dt <- ab_key[.(tv), .(athlete_id, y = y_raw, wt = w_total), nomatch = 0L]
    if (nrow(src_dt) < min_athletes || nrow(tgt_dt) < min_athletes) next
    m <- merge(src_dt, tgt_dt, by = "athlete_id")
    n_a <- nrow(m)
    if (n_a < min_athletes) next

    # Weight by bounded target reliability so noisy 1-mark outliers do not lever slope
    w_fit <- pmin(m$wt, 5)
    w_s <- w_fit / sum(w_fit)
    mx <- sum(w_s * m$x)
    my <- sum(w_s * m$y)
    dx <- m$x - mx
    dy <- m$y - my
    vx <- sum(w_s * dx^2)
    vy <- sum(w_s * dy^2)
    if (!is.finite(vx) || !is.finite(vy) || vx <= 1e-12 || vy <= 1e-12) next
    cxy <- sum(w_s * dx * dy)
    r <- cxy / sqrt(vx * vy)
    if (!is.finite(r) || r < min_r) next
    beta <- cxy / vx
    if (!is.finite(beta) || beta <= 0) next
    alpha <- my - beta * mx
    mse <- sum(w_s * (m$y - (alpha + beta * m$x))^2)

    em <- ev_meta[event_id == tv]
    sb <- if (nrow(em) && is.finite(em$sigma_between[1]) && em$sigma_between[1] > 0) em$sigma_between[1] else sqrt(vy)
    sw <- if (nrow(em) && is.finite(em$sigma_within[1]) && em$sigma_within[1] > 0) em$sigma_within[1] else 0.02
    mu0 <- if (nrow(em) && is.finite(em$prior_mu[1])) em$prior_mu[1] else my
    tau2 <- max(mse - sw^2, min_tau2_frac * sb^2)

    rows[[i]] <- data.table::data.table(
      src_event_id = sv, event_id = tv, group = as.character(pr$group[i]),
      n_athletes = as.integer(n_a), alpha = alpha, beta = beta,
      r = r, r2 = r^2, tau2 = tau2,
      prior_mu = mu0, sigma_between = sb, sigma_within = sw
    )
  }

  out <- data.table::rbindlist(Filter(Negate(is.null), rows))
  if (!nrow(out)) return(empty)
  out[]
}


#' Apply Empirical-Bayes cross-event transfer prior to ability estimates
#'
#' Replaces each athlete's unconditional event-mean shrinkage target `prior_mu`
#' with an athlete-specific Empirical-Bayes prior combining the population prior
#' and precision-weighted predictions from the athlete's rated neighbouring
#' events:
#' \deqn{P_{\text{nb}} = \frac{\gamma}{m^d} \sum_{s=1}^m \frac{1}{\tau_{s \to t}^2 + \beta_{s \to t}^2 \operatorname{SE}_s^2}, \qquad \mu_{\text{EB}} = \frac{P_0 \mu_0 + P_{\text{nb}} \bar{\mu}_{\text{nb}}}{P_0 + P_{\text{nb}}},}
#' where `m` is the number of matched source events and `d = source_damp`
#' (OOS-validated optimum `gamma = 0.75`, `source_damp = 0.5`) prevents
#' over-counting correlated neighbours.
#'
#' As an athlete accumulates target-event performances (`w_total`), conjugate
#' Empirical-Bayes shrinkage smoothly shifts weight from `mu_EB` to the
#' athlete's own `ability_raw`. When `include_debutants = TRUE`, athletes with
#' zero target-event marks (`n = 0`) who hold ratings in a source event can also
#' receive a target-event prior row.
#'
#' @param ability An [estimate_ability()] table.
#' @param transfer A transfer table from [fit_cross_event_transfer()]. `NULL` or
#'   empty returns `ability` unchanged.
#' @param target_events Optional character vector of target `event_id`s to
#'   update (and generate debutant priors for). Defaults to all target events
#'   present in `transfer` that also appear in `ability`.
#' @param gamma Overall transfer prior precision multiplier (OOS-tuned default
#'   `0.75`).
#' @param source_damp Correlated-source damping exponent `d` in `1 / m^d`
#'   (OOS-tuned default `0.5`).
#' @param include_debutants Logical; when `TRUE` (default), appends `n = 0`
#'   prior rows for athletes rated in a source event who have no row in a
#'   requested `target_events` event.
#' @return `ability` (a copy) with `prior_mu`, `shrinkage`, `ability`, and
#'   `ability_se` updated via conjugate Empirical Bayes (plus `transfer_n_sources`
#'   recording how many neighbouring events informed each row).
#' @seealso [fit_cross_event_transfer()], [default_cross_event_pairs()]
#' @export
apply_cross_event_prior <- function(ability,
                                    transfer = NULL,
                                    target_events = NULL,
                                    gamma = 0.75,
                                    source_damp = 0.5,
                                    include_debutants = TRUE) {
  ab <- .one_copy_dt(ability)
  if (is.null(transfer) || !nrow(ab)) return(ab[])
  tf <- data.table::as.data.table(transfer)
  if (!nrow(tf)) return(ab[])

  req_ab <- c("athlete_id", "event_id", "ability", "ability_raw", "sigma",
              "w_total", "shrinkage", "prior_mu", "sigma_between")
  miss_ab <- setdiff(req_ab, names(ab))
  if (length(miss_ab)) {
    cli::cli_abort("{.arg ability} is missing required column{?s}: {.field {miss_ab}}.")
  }
  req_tf <- c("src_event_id", "event_id", "alpha", "beta", "tau2")
  miss_tf <- setdiff(req_tf, names(tf))
  if (length(miss_tf)) {
    cli::cli_abort("{.arg transfer} is missing required column{?s}: {.field {miss_tf}}.")
  }
  if (!is.numeric(gamma) || length(gamma) != 1L || !is.finite(gamma) || gamma < 0) {
    cli::cli_abort("{.arg gamma} must be a single non-negative number.")
  }
  if (!is.numeric(source_damp) || length(source_damp) != 1L || !is.finite(source_damp) || source_damp < 0) {
    cli::cli_abort("{.arg source_damp} must be a single non-negative number.")
  }
  if (gamma == 0) {
    ab[, transfer_n_sources := 0L]
    return(ab[])
  }

  key_type <- class(ab$athlete_id)
  ab[, athlete_id := as.character(athlete_id)]

  if (is.null(target_events)) {
    target_events <- intersect(unique(tf$event_id), unique(ab$event_id))
  }
  tf <- tf[event_id %in% target_events & is.finite(alpha) & is.finite(beta) &
             beta > 0 & is.finite(tau2) & tau2 > 0]
  if (!nrow(tf)) {
    ab[, transfer_n_sources := 0L]
    if (identical(key_type, "integer")) ab[, athlete_id := as.integer(athlete_id)]
    return(ab[])
  }

  # Source ratings come from the input ability table before any target update.
  src_ab <- ab[event_id %in% unique(tf$src_event_id) & is.finite(ability),
               .(athlete_id,
                 src_event_id = event_id,
                 src_mu = ability,
                 src_var = if ("ability_se" %in% names(ab)) {
                   data.table::fifelse(is.finite(ability_se) & ability_se > 0,
                                       ability_se^2, sigma^2 / pmax(w_total, 1e-6))
                 } else {
                   sigma^2 / pmax(w_total, 1e-6)
                 })]
  if (!nrow(src_ab)) {
    ab[, transfer_n_sources := 0L]
    if (identical(key_type, "integer")) ab[, athlete_id := as.integer(athlete_id)]
    return(ab[])
  }

  # Compute implied target predictions link by link to bound peak memory.
  data.table::setkey(src_ab, src_event_id)
  acc <- vector("list", nrow(tf))
  for (i in seq_len(nrow(tf))) {
    sv <- tf$src_event_id[i]
    tv <- tf$event_id[i]
    part <- src_ab[.(sv), nomatch = 0L]
    if (!nrow(part)) next
    b <- tf$beta[i]
    imp_mu <- tf$alpha[i] + b * part$src_mu
    imp_var <- tf$tau2[i] + (b^2) * part$src_var
    imp_prec <- 1 / imp_var
    ok <- is.finite(imp_mu) & is.finite(imp_prec) & imp_prec > 0
    if (!any(ok)) next
    acc[[i]] <- data.table::data.table(
      athlete_id = part$athlete_id[ok],
      event_id   = tv,
      imp_prec   = imp_prec[ok],
      imp_wmu    = imp_prec[ok] * imp_mu[ok]
    )
  }
  edges <- data.table::rbindlist(Filter(Negate(is.null), acc))
  if (!nrow(edges)) {
    ab[, transfer_n_sources := 0L]
    if (identical(key_type, "integer")) ab[, athlete_id := as.integer(athlete_id)]
    return(ab[])
  }

  agg <- edges[, .(
    .raw_prec = sum(imp_prec),
    .nb_mu    = sum(imp_wmu) / sum(imp_prec),
    .n_srcs   = .N
  ), by = .(athlete_id, event_id)]
  agg[, .nb_prec := (gamma / (.n_srcs^source_damp)) * .raw_prec]

  # Optional debutant rows (n = 0 in target event, rated in at least one source)
  deb_rows <- NULL
  if (isTRUE(include_debutants)) {
    existing <- ab[, .(athlete_id, event_id)]
    deb <- agg[!existing, on = .(athlete_id, event_id)]
    if (nrow(deb)) {
      # Resolve target event metadata from ability table first, then transfer table
      ev_info <- ab[, .(
        .mu0 = stats::median(prior_mu[is.finite(prior_mu)]),
        .sb  = stats::median(sigma_between[is.finite(sigma_between) & sigma_between > 0]),
        .sw  = stats::median(sigma[is.finite(sigma) & sigma > 0])
      ), by = event_id]
      tf_info <- tf[, .(
        .tf_mu0 = if ("prior_mu" %in% names(tf)) stats::median(prior_mu[is.finite(prior_mu)]) else NA_real_,
        .tf_sb  = if ("sigma_between" %in% names(tf)) stats::median(sigma_between[is.finite(sigma_between) & sigma_between > 0]) else NA_real_,
        .tf_sw  = if ("sigma_within" %in% names(tf)) stats::median(sigma_within[is.finite(sigma_within) & sigma_within > 0]) else NA_real_
      ), by = event_id]
      deb[ev_info, `:=`(.mu0 = i..mu0, .sb = i..sb, .sw = i..sw), on = "event_id"]
      deb[tf_info, `:=`(
        .mu0 = data.table::fifelse(is.finite(.mu0), .mu0, i..tf_mu0),
        .sb  = data.table::fifelse(is.finite(.sb),  .sb,  i..tf_sb),
        .sw  = data.table::fifelse(is.finite(.sw),  .sw,  i..tf_sw)
      ), on = "event_id"]
      deb <- deb[is.finite(.mu0) & is.finite(.sb) & .sb > 0]
      if (nrow(deb)) {
        deb[!is.finite(.sw) | .sw <= 0, .sw := .sb * 0.5]
        deb[, .P0 := 1 / (.sb^2)]
        deb[, .P_prior := .P0 + .nb_prec]
        deb[, .mu_eb := (.P0 * .mu0 + .nb_prec * .nb_mu) / .P_prior]
        deb[, .se_eb := 1 / sqrt(.P_prior)]

        deb_rows <- data.table::data.table(
          athlete_id = deb$athlete_id,
          event_id   = deb$event_id,
          ability    = deb$.mu_eb,
          ability_raw = NA_real_,
          sigma      = deb$.sw,
          w_total    = 0,
          shrinkage  = 1,
          prior_mu   = deb$.mu_eb,
          sigma_between = deb$.sb,
          transfer_n_sources = deb$.n_srcs
        )
        if ("ability_se" %in% names(ab)) deb_rows[, ability_se := deb$.se_eb]
        if ("n" %in% names(ab))          deb_rows[, n := 0L]
        if ("n_eff" %in% names(ab))      deb_rows[, n_eff := 0]
        if ("sigma_marks" %in% names(ab)) deb_rows[, sigma_marks := deb$.sw]
        if ("sigma_raw" %in% names(ab))  deb_rows[, sigma_raw := NA_real_]
        if ("sigma_rob" %in% names(ab))  deb_rows[, sigma_rob := NA_real_]
        if ("recent_mean" %in% names(ab)) deb_rows[, recent_mean := NA_real_]
        if ("age_ref" %in% names(ab))    deb_rows[, age_ref := NA_real_]
        if ("last_date" %in% names(ab))  deb_rows[, last_date := as.Date(NA)]
        if ("ability_peak" %in% names(ab)) deb_rows[, ability_peak := deb$.mu_eb]
      }
    }
  }

  # Update existing target rows with conjugate EB shrinkage
  ab[agg, `:=`(.nb_prec = i..nb_prec, .nb_mu = i..nb_mu, transfer_n_sources = i..n_srcs),
     on = .(athlete_id, event_id)]
  ab[is.na(transfer_n_sources), transfer_n_sources := 0L]

  hit <- is.finite(ab$.nb_prec) & ab$.nb_prec > 0 &
    is.finite(ab$sigma_between) & ab$sigma_between > 0 &
    is.finite(ab$sigma) & ab$sigma > 0 &
    is.finite(ab$prior_mu)
  if (any(hit)) {
    # Effective shrinkage sigma matches the exact kappa implied by ab$shrinkage
    # when shrinkage is in (0, 1), preserving custom sigma_parts/target_shrink.
    P0 <- 1 / (ab$sigma_between[hit]^2)
    P_nb <- ab$.nb_prec[hit]
    P_prior <- P0 + P_nb
    mu_eb <- (P0 * ab$prior_mu[hit] + P_nb * ab$.nb_mu[hit]) / P_prior

    # Infer target evidence precision consistent with existing shrinkage & sigma_between:
    # Existing: shrinkage = P0 / (P_tgt + P0) => P_tgt = P0 * (1 - shrinkage) / shrinkage
    s_old <- ab$shrinkage[hit]
    w_old <- ab$w_total[hit]
    sig_old <- ab$sigma[hit]
    P_tgt <- ifelse(
      is.finite(s_old) & s_old > 1e-12 & s_old < 1,
      P0 * (1 - s_old) / s_old,
      w_old / (sig_old^2)
    )
    P_tgt[!is.finite(P_tgt) | P_tgt < 0] <- 0
    s_new <- P_prior / (P_tgt + P_prior)

    raw_v <- ab$ability_raw[hit]
    ab_new <- ifelse(is.finite(raw_v) & P_tgt > 0,
                     (P_tgt * raw_v + P_prior * mu_eb) / (P_tgt + P_prior),
                     mu_eb)

    ab[hit, `:=`(
      prior_mu  = mu_eb,
      shrinkage = s_new,
      ability   = ab_new
    )]
    if ("ability_se" %in% names(ab)) {
      ab[hit, ability_se := 1 / sqrt(P_tgt + P_prior)]
    }
    if ("ability_peak" %in% names(ab) && "ability_raw_peak" %in% names(ab)) {
      rp <- ab$ability_raw_peak[hit]
      ab[hit, ability_peak := ifelse(is.finite(rp) & P_tgt > 0,
                                     (P_tgt * rp + P_prior * mu_eb) / (P_tgt + P_prior),
                                     mu_eb)]
    }
  }
  ab[, c(".nb_prec", ".nb_mu") := NULL]

  if (!is.null(deb_rows) && nrow(deb_rows)) {
    # Align columns in ab's order
    extra_cols <- setdiff(names(ab), names(deb_rows))
    for (col in extra_cols) deb_rows[, (col) := NA]
    deb_rows <- deb_rows[, names(ab), with = FALSE]
    ab <- data.table::rbindlist(list(ab, deb_rows), use.names = TRUE, fill = TRUE)
  }

  if (identical(key_type, "integer")) ab[, athlete_id := as.integer(athlete_id)]
  ab[]
}
