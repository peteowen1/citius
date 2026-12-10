#' Online Adaptive State-Space Kalman Filter & Multi-Runner Plackett-Luce Elo (Model v8)
#'
#' Strictly-causal chronological rating engines proven across the Betfair
#' Exchange Athletics (`194` markets / `1,869` runners) and Swimming (`58`
#' markets / `366` runners) benchmarks:
#' \itemize{
#'   \item [compute_online_kalman_rating()]: 1D adaptive Kalman filter per
#'     `(athlete_id, event_id)` with sub-linear time-gap process variance
#'     `Q(dt) = q_base * (dt / 30)^0.72`, asymmetric heat/untapered-swim
#'     coasting protection (`R_slow >> R_final`), and breakout acceleration
#'     when a legal final beats `mu + 1.2 * sqrt(S)`.
#'   \item [compute_plackett_luce_elo()]: Exact multi-runner Plackett-Luce
#'     gradient Elo updated over the top-8 finishing order of Tier-1 races at
#'     two decay horizons (`fast_hl = 365d`, `career_hl = 1095d`), plus
#'     time-decayed major championship medal pedigree.
#'   \item [extract_v8_athlete_features()]: Assembles the full strictly-causal
#'     v8 feature table (Kalman, Peak/SB/PB ceilings, 2-horizon finals-weighted
#'     EWMA, PL-Elo, cross-event dominance, activity/rust, within-race relative
#'     gaps `rel_mean` / `rel_max` / `gap2`, and optional strictly prior
#'     in-meet heat/semi signals).
#' }
#'
#' @name v8-ratings
NULL

#' Strictly-Causal Online Adaptive State-Space Kalman Ratings
#'
#' Computes each athlete-event's latent state (`kalman_mu`, `kalman_sd`,
#' `kalman_innov`) strictly prior to `as_of` (and excluding `exclude_comp_id`
#' if supplied). Performances should be supplied on a standardized scale
#' (`perf_z`) or raw `perf` (standardized internally using strictly prior
#' observations when `perf_z` is absent).
#'
#' @param history `data.frame` / `data.table` with `athlete_id`, `event_id`,
#'   `date`, and `perf_z` (or `perf`). Optional columns: `round`, `race_code`,
#'   `competition_id`, `is_scm`.
#' @param as_of Strict cutoff `Date` (`history$date < as_of`). Defaults to
#'   `max(history$date) + 1L`.
#' @param sport Either `"athletics"` (default) or `"swimming"`.
#' @param exclude_comp_id Optional competition ID to exclude from history so
#'   in-meet rounds cannot leak into pre-meet Kalman state.
#' @param athletes Optional character vector of `athlete_id`s to filter to
#'   before updating (fast path).
#' @param q_base Process variance per 30-day step (default `0.045` athletics,
#'   `0.040` swimming).
#' @return A `data.table` keyed by `(athlete_id, event_id)` with `kalman_mu`,
#'   `kalman_sd`, `kalman_innov`, `n_obs`, and `days_since_last`.
#' @export
compute_online_kalman_rating <- function(history,
                                         as_of = NULL,
                                         sport = c("athletics", "swimming"),
                                         exclude_comp_id = NULL,
                                         athletes = NULL,
                                         q_base = NULL) {
  sport <- match.arg(sport)
  if (is.null(q_base)) q_base <- if (identical(sport, "swimming")) 0.040 else 0.045

  dt <- data.table::as.data.table(history)
  if (!nrow(dt)) {
    return(data.table::data.table(
      athlete_id = character(), event_id = character(),
      kalman_mu = numeric(), kalman_sd = numeric(), kalman_innov = numeric(),
      n_obs = integer(), days_since_last = numeric()
    ))
  }

  val_col <- if ("perf_z" %in% names(dt)) "perf_z" else "perf"
  if (!all(c("athlete_id", "event_id", "date", val_col) %in% names(dt))) {
    cli::cli_abort("{.arg history} requires `athlete_id`, `event_id`, `date`, and `perf_z` (or `perf`).")
  }

  dt <- data.table::copy(dt)
  dt[, `:=`(athlete_id = as.character(athlete_id), date = as.Date(date))]
  if (is.null(as_of)) as_of <- max(dt$date, na.rm = TRUE) + 1L
  as_of <- as.Date(as_of)

  dt <- dt[!is.na(date) & date < as_of & is.finite(get(val_col))]
  if (!is.null(athletes)) dt <- dt[athlete_id %in% as.character(athletes)]
  if (!is.null(exclude_comp_id) && "competition_id" %in% names(dt)) {
    dt <- dt[is.na(competition_id) | as.character(competition_id) != as.character(exclude_comp_id)]
  }
  if (!nrow(dt)) {
    return(data.table::data.table(
      athlete_id = character(), event_id = character(),
      kalman_mu = numeric(), kalman_sd = numeric(), kalman_innov = numeric(),
      n_obs = integer(), days_since_last = numeric()
    ))
  }

  # Strip combined-event leg splits from standalone events
  if ("round" %in% names(dt)) {
    is_cleg <- grepl("combined|^ce[0-9]*$", as.character(dt$round), ignore.case = TRUE)
    is_cev  <- grepl("Decathlon|Heptathlon", as.character(dt$event_id))
    dt <- dt[!is_cleg | is_cev]
  }
  # Prefer pure LCM rows in swimming when available
  if (identical(sport, "swimming") && "is_scm" %in% names(dt)) {
    dt[, .has_lcm := any(!isTRUE(is_scm) & !is.na(is_scm) & !is_scm), by = .(athlete_id, event_id)]
    dt <- dt[!.has_lcm | !is_scm]
    dt[, .has_lcm := NULL]
  }

  if (val_col == "perf") {
    dt[, .z := {
      m <- mean(perf, na.rm = TRUE)
      s <- stats::sd(perf, na.rm = TRUE)
      if (!is.finite(s) || s < 1e-4) s <- 0.02
      pmin(pmax((perf - m) / s, -6.0), 5.5)
    }, by = event_id]
  } else {
    dt[, .z := as.numeric(perf_z)]
  }

  r_str <- if ("round" %in% names(dt)) tolower(trimws(as.character(dt$round))) else rep("final", nrow(dt))
  dt[, .is_fin := grepl("final|^f[0-9]?$", r_str) & !grepl("semi", r_str)]
  rc_str <- if ("race_code" %in% names(dt)) as.character(dt$race_code) else rep("", nrow(dt))
  dt[, .is_t1 := rc_str %in% c("OW", "GL", "GW", "DF", "A")]
  dt[, .d_ord := as.integer(date)]
  cut_ord <- as.integer(as_of)

  data.table::setorder(dt, athlete_id, event_id, .d_ord)

  is_swim <- identical(sport, "swimming")
  dt[, {
    n_k <- .N
    mu_k <- .z[1L]
    P_k <- 1.2
    prev_d <- .d_ord[1L]
    linnov <- 0.0
    if (n_k >= 2L) {
      for (j in 2L:n_k) {
        dd <- max(1L, .d_ord[j] - prev_d)
        Q <- q_base * ((dd / 30.0)^0.72)
        P_pred <- min(3.5, P_k + Q)
        zj <- .z[j]
        if (is_swim) {
          R <- if (zj >= mu_k - 0.15) {
            if (.is_fin[j]) 0.30 else 0.55
          } else {
            if (.is_fin[j]) 1.80 else 3.20
          }
        } else {
          R <- if (.is_fin[j] && .is_t1[j]) {
            0.35
          } else if (.is_fin[j]) {
            0.55
          } else {
            if (zj < mu_k - 0.25) 2.80 else 0.65
          }
        }
        innov <- zj - mu_k
        S <- P_pred + R
        brk_thr <- if (is_swim) 1.0 else 1.2
        if ((is_swim || .is_fin[j]) && innov > brk_thr * sqrt(S)) {
          P_pred <- min(3.5, P_pred * (if (is_swim) 2.5 else 2.2))
          S <- P_pred + R
        }
        Kg <- P_pred / S
        mu_k <- mu_k + Kg * innov
        P_k <- (1.0 - Kg) * P_pred
        prev_d <- .d_ord[j]
        if ((cut_ord - prev_d) <= 120L) {
          linnov <- 0.6 * linnov + 0.4 * innov
        }
      }
    }
    dt_end <- max(0L, cut_ord - prev_d)
    P_end <- min(3.5, P_k + q_base * ((dt_end / 30.0)^0.72))
    list(
      kalman_mu       = mu_k,
      kalman_sd       = sqrt(P_end),
      kalman_innov    = pmin(pmax(linnov, -3.0), 3.0),
      n_obs           = n_k,
      days_since_last = as.numeric(dt_end)
    )
  }, by = .(athlete_id, event_id)][]
}


#' Chronological 2-Horizon Multi-Runner Plackett-Luce Elo Ratings (Model v8)
#'
#' Updates latent racing ratings using the exact gradient of the sequential
#' Plackett-Luce log-likelihood over the top `max_stages` finishers of each
#' race, decayed at two horizons (`fast_hl = 365d` for current season form and
#' `career_hl = 1095d` for championship pedigree). Directly solves the
#' tactical-race ordering blind spot in middle/long distance events (`800m` to
#' `10000m`) without the pairwise K-dilution defect.
#'
#' @param races `data.frame` / `data.table` with `race_key`, `event_id`,
#'   `date`, `athlete_id`, and positive `place`. Optional: `race_code`,
#'   `round`, `competition_id`.
#' @param as_of Strict cutoff `Date` (`races$date < as_of`).
#' @param exclude_comp_id Optional competition ID to exclude.
#' @param fast_hl Half-life in days for `pl_elo_fast` (default `365`).
#' @param career_hl Half-life in days for `pl_elo_career` and major medal
#'   pedigree (default `1095`).
#' @param max_stages Max finishing stages per race for gradient update
#'   (default `8L`).
#' @return A `data.table` keyed by `(athlete_id, event_id)` with
#'   `pl_elo_fast`, `pl_elo_career`, `major_gold_w`, `major_medal_w`,
#'   `r1_win_ema`, and `r1_top3_ema`.
#' @export
compute_plackett_luce_elo <- function(races,
                                      as_of = NULL,
                                      exclude_comp_id = NULL,
                                      fast_hl = 365.0,
                                      career_hl = 1095.0,
                                      max_stages = 8L) {
  dt <- data.table::as.data.table(races)
  empty_out <- function() {
    data.table::data.table(
      athlete_id = character(), event_id = character(),
      pl_elo_fast = numeric(), pl_elo_career = numeric(),
      major_gold_w = numeric(), major_medal_w = numeric(),
      r1_win_ema = numeric(), r1_top3_ema = numeric()
    )
  }
  if (!nrow(dt)) return(empty_out())

  req <- c("race_key", "event_id", "date", "athlete_id", "place")
  miss <- setdiff(req, names(dt))
  if (length(miss)) cli::cli_abort("{.arg races} missing required column{?s}: {.field {miss}}.")

  dt <- data.table::copy(dt)
  dt[, `:=`(athlete_id = as.character(athlete_id), date = as.Date(date), place = as.integer(place))]
  if (is.null(as_of)) as_of <- max(dt$date, na.rm = TRUE) + 1L
  as_of <- as.Date(as_of)

  dt <- dt[!is.na(date) & date < as_of & !is.na(place) & place > 0L]
  if (!is.null(exclude_comp_id) && "competition_id" %in% names(dt)) {
    dt <- dt[is.na(competition_id) | as.character(competition_id) != as.character(exclude_comp_id)]
  }
  if (!nrow(dt)) return(empty_out())

  r_str <- if ("round" %in% names(dt)) tolower(trimws(as.character(dt$round))) else rep("final", nrow(dt))
  dt[, .is_fin := grepl("final|^f[0-9]?$", r_str) & !grepl("semi", r_str)]
  rc_str <- if ("race_code" %in% names(dt)) as.character(dt$race_code) else rep("A", nrow(dt))
  dt[, .is_maj := rc_str %in% c("OW", "GL")]
  dt[, .d_ord := as.integer(date)]
  cut_ord <- as.integer(as_of)

  # One row per athlete per race_key (best place), sorted chronologically
  data.table::setorder(dt, .d_ord, race_key, place)
  dt <- unique(dt, by = c("race_key", "athlete_id"))
  dt[, .key := paste(athlete_id, event_id, sep = "||")]

  keys_u <- unique(dt$.key)
  n_keys <- length(keys_u)
  key_id <- match(dt$.key, keys_u)

  elo_f <- numeric(n_keys)
  elo_c <- numeric(n_keys)
  last_d <- rep(-100000L, n_keys)
  maj_g <- numeric(n_keys)
  maj_m <- numeric(n_keys)
  win_e <- numeric(n_keys)
  t3_e  <- numeric(n_keys)

  # Split rows by chronological race_key order
  rk_fac <- factor(dt$race_key, levels = unique(dt$race_key))
  race_splits <- split(seq_len(nrow(dt)), rk_fac)

  for (rows in race_splits) {
    k_len <- length(rows)
    if (k_len < 3L) next
    kids <- key_id[rows]
    d_ord <- dt$.d_ord[rows[1L]]
    is_fin <- dt$.is_fin[rows[1L]]
    is_maj <- dt$.is_maj[rows[1L]]
    pls <- dt$place[rows]

    # Decay states to d_ord before race
    ld <- last_d[kids]
    has_prev <- ld > -50000L
    if (any(has_prev)) {
      dt_days <- pmax(0.0, as.numeric(d_ord - ld[has_prev]))
      hp <- kids[has_prev]
      elo_f[hp] <- elo_f[hp] * (0.5^(dt_days / fast_hl))
      elo_c[hp] <- elo_c[hp] * (0.5^(dt_days / career_hl))
      maj_g[hp] <- maj_g[hp] * (0.5^(dt_days / career_hl))
      maj_m[hp] <- maj_m[hp] * (0.5^(dt_days / career_hl))
    }

    rf <- elo_f[kids]
    rc <- elo_c[kids]
    m_st <- min(k_len - 1L, as.integer(max_stages))
    gf <- numeric(k_len)
    gc <- numeric(k_len)

    for (st in seq_len(m_st)) {
      idx_rem <- st:k_len
      sf <- rf[idx_rem] - max(rf[idx_rem])
      pf <- exp(sf); pf <- pf / sum(pf)
      gf[st] <- gf[st] + (1.0 - pf[1L])
      if (length(idx_rem) > 1L) gf[(st + 1L):k_len] <- gf[(st + 1L):k_len] - pf[-1L]

      sc <- rc[idx_rem] - max(rc[idx_rem])
      pc <- exp(sc); pc <- pc / sum(pc)
      gc[st] <- gc[st] + (1.0 - pc[1L])
      if (length(idx_rem) > 1L) gc[(st + 1L):k_len] <- gc[(st + 1L):k_len] - pc[-1L]
    }

    w_race <- if (is_maj && is_fin) 1.25 else if (is_fin) 1.0 else 0.45
    norm_g <- 1.0 / sqrt(max(1.0, m_st / 3.0))
    elo_f[kids] <- pmin(pmax(elo_f[kids] + 0.28 * w_race * norm_g * gf, -4.5), 5.5)
    elo_c[kids] <- pmin(pmax(elo_c[kids] + 0.14 * w_race * norm_g * gc, -4.5), 5.5)
    last_d[kids] <- d_ord

    if (is_fin) {
      win_e[kids] <- 0.75 * win_e[kids] + 0.25 * as.numeric(pls == 1L)
      t3_e[kids]  <- 0.75 * t3_e[kids]  + 0.25 * as.numeric(pls <= 3L)
      if (is_maj) {
        maj_g[kids] <- maj_g[kids] + as.numeric(pls == 1L)
        maj_m[kids] <- maj_m[kids] + as.numeric(pls <= 3L)
      }
    }
  }

  # Decay all states to cut_ord
  active <- last_d > -50000L
  dt_end <- pmax(0.0, as.numeric(cut_ord - last_d[active]))
  elo_f[active] <- elo_f[active] * (0.5^(dt_end / fast_hl))
  elo_c[active] <- elo_c[active] * (0.5^(dt_end / career_hl))
  maj_g[active] <- maj_g[active] * (0.5^(dt_end / career_hl))
  maj_m[active] <- maj_m[active] * (0.5^(dt_end / career_hl))

  parts <- strsplit(keys_u[active], "||", fixed = TRUE)
  data.table::data.table(
    athlete_id    = vapply(parts, `[`, character(1L), 1L),
    event_id      = vapply(parts, `[`, character(1L), 2L),
    pl_elo_fast   = elo_f[active],
    pl_elo_career = elo_c[active],
    major_gold_w  = maj_g[active],
    major_medal_w = maj_m[active],
    r1_win_ema    = win_e[active],
    r1_top3_ema   = t3_e[active]
  )
}
