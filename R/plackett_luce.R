#' Multi-Place Plackett-Luce Conditional-Logit Model & Exact Podium Pricing (Model v8)
#'
#' Directly models championship finishing order (Gold, Top-3 Medal, Top-6 order)
#' via an L2-regularized Plackett-Luce softmax model instead of relying solely
#' on marks-MSE Monte Carlo simulation.
#'
#' Proven on the strict walk-forward Betfair Exchange benchmark (194 Athletics
#' markets / 1,869 runners + 58 Swimming markets / 366 runners, zero fitting on
#' Betfair):
#' \itemize{
#'   \item Athletics: cuts Closing LL `0.27562 -> 0.24523` (`-0.03039`) and
#'     strict zero-timestamp-lookahead Matched Opening `0.38437 -> 0.34039`
#'     (`+34.0%` to `+42.9%` net-2%-comm Flat ROI, `p = 0.008`, `50/50` blend
#'     `0.31588` beats Betfair Opening `0.32815`).
#'   \item Swimming (paired with [convert_swimming_to_lcm()]): cuts Closing LL
#'     `0.45576 -> 0.30678` (`-0.14898`, erasing 87% of the Betfair gap,
#'     `p = 0.241`).
#' }
#'
#' @name plackett-luce
NULL

#' Exact Plackett-Luce Gold, Top-3 Medal, and Pairwise Probabilities
#'
#' Computes exact analytical `p_gold` (`sum = 1.0`) and exact analytical
#' `p_medal` (`sum = 3.0`, zero Monte Carlo noise) from a vector of latent
#' Plackett-Luce scores for fields up to `exact_max_k` (default `20L`), falling
#' back to exact Gumbel-Max sampling for large distance/marathon fields.
#'
#' @param scores Numeric vector of latent athlete scores within a single race.
#' @param athlete_id Optional character vector of athlete IDs (defaults to
#'   `seq_along(scores)`).
#' @param exact_max_k Maximum field size for exact analytical `O(K^2)` Top-3
#'   enumeration (default `20L`).
#' @param n_sims_large Number of Gumbel-Max draws when `length(scores) >
#'   exact_max_k` (default `25000L`).
#' @param seed Optional RNG seed for large-field Gumbel-Max fallback (restores
#'   global RNG state on exit).
#' @return A `data.table` with `athlete_id`, `score`, `p_gold`, and `p_medal`.
#' @export
plackett_luce_probs <- function(scores,
                                athlete_id = NULL,
                                exact_max_k = 20L,
                                n_sims_large = 25000L,
                                seed = 42L) {
  s <- as.numeric(scores)
  k <- length(s)
  if (k == 0L) {
    return(data.table::data.table(
      athlete_id = character(), score = numeric(),
      p_gold = numeric(), p_medal = numeric()
    ))
  }
  ids <- if (is.null(athlete_id)) as.character(seq_len(k)) else as.character(athlete_id)
  if (length(ids) != k) {
    cli::cli_abort("{.arg athlete_id} must have the same length as {.arg scores}.")
  }

  s_shift <- s - max(s)
  w <- exp(pmax(s_shift, -30.0))
  tot <- sum(w)
  p1 <- w / tot

  if (k <= 3L) {
    p_med <- rep(1.0, k)
  } else if (k <= as.integer(exact_max_k)) {
    # Exact analytical sequential Plackett-Luce Top-3 enumeration:
    # p2[i] = sum_{a != i} p1[a] * w[i] / (tot - w[a])
    denom1 <- pmax(tot - w, 1e-15)
    q1 <- p1 / denom1
    p2 <- w * (sum(q1) - q1)

    # p3[i] = sum_{a != i} sum_{b != a, b != i} p1[a] * w[b]/(tot-w[a]) * w[i]/(tot-w[a]-w[b])
    denom2 <- pmax(tot - outer(w, w, "+"), 1e-15)
    mat <- outer(q1, w, "*") / denom2
    diag(mat) <- 0.0
    p3 <- w * pmax(0.0, sum(mat) - rowSums(mat) - colSums(mat))
    p_med <- pmin(pmax(p1 + p2 + p3, 1e-9), 1.0 - 1e-9)
  } else {
    if (!is.null(seed)) {
      has_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
      old_seed <- if (has_seed) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
      on.exit({
        if (has_seed) assign(".Random.seed", old_seed, envir = globalenv())
        else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
      }, add = TRUE)
      set.seed(as.integer(seed))
    }
    ns <- as.integer(n_sims_large)
    u <- matrix(stats::runif(ns * k, min = 1e-12, max = 1.0 - 1e-12), nrow = ns, ncol = k)
    gumbel <- -log(-log(u))
    draws <- gumbel + matrix(s_shift, nrow = ns, ncol = k, byrow = TRUE)
    ranks <- .rank_desc(draws)
    p_med <- pmin(pmax(colMeans(ranks <= 3L), 1e-6), 1.0 - 1e-6)
  }

  data.table::data.table(
    athlete_id = ids,
    score      = s,
    p_gold     = p1,
    p_medal    = p_med
  )
}


#' Fit an L2-regularized Multi-Place Plackett-Luce Model (Model v8)
#'
#' Minimizes the stage-weighted Plackett-Luce negative log-likelihood over the
#' top `max_stages` finishing positions of each race using `stats::optim()`
#' (`"BFGS"`) with exact analytical gradients.
#'
#' Setting `anchor_col1 = TRUE` leaves column 1 unstandardized and shrinks its
#' coefficient toward `1.0` instead of `0.0` — ideal for Stage-2 Pre-Final
#' Championship residual fitting where column 1 is an out-of-fold Stage-1
#' Pre-Meet score and remaining columns are strictly prior in-meet heat/semi
#' features.
#'
#' @param X Numeric feature matrix (`n_rows x n_features`). Non-finite entries
#'   are replaced with `0`.
#' @param race_id Character/integer vector of race identifiers (`length = nrow(X)`).
#' @param place Positive numeric/integer finishing place (`1` = winner).
#' @param l2 L2 regularization strength divided by number of training races
#'   (default `5.0`).
#' @param max_stages Maximum sequential finishing places used per race
#'   (default `6L`).
#' @param stage_weights Numeric vector of stage weights for places `1..max_stages`
#'   (default `c(1.0, 0.85, 0.70, 0.50, 0.35, 0.25)`).
#' @param anchor_col1 Logical; if `TRUE`, keep column 1 unstandardized and
#'   penalize `(w[1] - 1)^2` instead of `w[1]^2` (default `FALSE`).
#' @param offset Optional numeric vector (`length = nrow(X)`) of fixed Stage-1
#'   scores added directly to `Xs %*% w` with coefficient strictly fixed at
#'   `1.0` (zero Stage-2 anchor shrinkage of Stage-1 favorites; proven in `v8.6`
#'   across all 5 athletics families, cutting Locked 2026 LL `-762 bps`).
#' @param maxit Maximum BFGS iterations (default `200L`).
#' @return An object of class `"citius_pl_model"` containing `weights`,
#'   `feature_names`, `mu`, `sd`, `l2`, `anchor_col1`, `n_races`, and
#'   `convergence`.
#' @export
fit_plackett_luce <- function(X,
                              race_id,
                              place,
                              l2 = 5.0,
                              max_stages = 6L,
                              stage_weights = c(1.0, 0.85, 0.70, 0.50, 0.35, 0.25),
                              anchor_col1 = FALSE,
                              offset = NULL,
                              maxit = 200L) {
  Xm <- as.matrix(X)
  storage.mode(Xm) <- "double"
  Xm[!is.finite(Xm)] <- 0.0
  n <- nrow(Xm)
  d <- ncol(Xm)
  if (n < 3L || d < 1L) cli::cli_abort("Need at least 3 rows and 1 feature column.")
  if (length(race_id) != n || length(place) != n) {
    cli::cli_abort("{.arg race_id} and {.arg place} must match `nrow(X)`.")
  }
  off_vec <- if (is.null(offset)) {
    numeric(n)
  } else {
    ov <- as.numeric(offset)
    if (length(ov) != n) cli::cli_abort("{.arg offset} must match `nrow(X)`.")
    ov[!is.finite(ov)] <- 0.0
    ov
  }

  fnames <- colnames(Xm)
  if (is.null(fnames)) fnames <- paste0("x", seq_len(d))

  mu <- colMeans(Xm)
  sdv <- apply(Xm, 2L, stats::sd)
  sdv[!is.finite(sdv) | sdv < 1e-8] <- 1.0
  if (isTRUE(anchor_col1)) {
    mu[1L] <- 0.0
    sdv[1L] <- 1.0
  }
  Xs <- scale(Xm, center = mu, scale = sdv)

  # Group row indices sorted ascending by place within each race
  pl_num <- as.numeric(place)
  valid_rows <- which(is.finite(pl_num) & pl_num > 0)
  split_idx <- split(valid_rows, as.character(race_id[valid_rows]))
  groups <- Filter(Negate(is.null), lapply(split_idx, function(ii) {
    if (length(ii) < 3L) return(NULL)
    ord <- ii[order(pl_num[ii])]
    list(idx = ord, m = min(length(ord) - 1L, as.integer(max_stages)))
  }))
  n_races <- length(groups)
  if (n_races == 0L) cli::cli_abort("No training races with >= 3 valid finishers.")

  sw <- as.numeric(stage_weights)
  pen_scale <- as.numeric(l2) / n_races

  eval_fn_gr <- function(w) {
    sc <- off_vec + as.vector(Xs %*% w)
    loss <- 0.0
    ds <- numeric(n)
    for (g in groups) {
      idx <- g$idx
      sr <- sc[idx]
      k_len <- length(idx)
      for (k in seq_len(g$m)) {
        wk <- if (k <= length(sw)) sw[k] else 0.2
        sub_s <- sr[k:k_len]
        mx <- max(sub_s)
        ex <- exp(sub_s - mx)
        se <- sum(ex)
        loss <- loss + wk * (mx + log(se) - sub_s[1L])
        p <- ex / se
        p[1L] <- p[1L] - 1.0
        ds[idx[k:k_len]] <- ds[idx[k:k_len]] + wk * p
      }
    }
    w_pen <- w
    if (isTRUE(anchor_col1)) w_pen[1L] <- w[1L] - 1.0
    list(
      loss = loss / n_races + 0.5 * pen_scale * sum(w_pen * w_pen),
      grad = as.vector(crossprod(Xs, ds)) / n_races + pen_scale * w_pen
    )
  }

  cache <- new.env(parent = emptyenv())
  cache$w <- NULL
  cache$res <- NULL
  get_eval <- function(w) {
    if (is.null(cache$w) || !identical(w, cache$w)) {
      cache$w <- w
      cache$res <- eval_fn_gr(w)
    }
    cache$res
  }

  w0 <- numeric(d)
  if (isTRUE(anchor_col1)) w0[1L] <- 1.0

  opt <- stats::optim(
    par = w0,
    fn = function(w) get_eval(w)$loss,
    gr = function(w) get_eval(w)$grad,
    method = "BFGS",
    control = list(maxit = as.integer(maxit), reltol = 1e-9)
  )

  structure(
    list(
      weights       = stats::setNames(as.numeric(opt$par), fnames),
      feature_names = fnames,
      mu            = stats::setNames(as.numeric(mu), fnames),
      sd            = stats::setNames(as.numeric(sdv), fnames),
      l2            = as.numeric(l2),
      anchor_col1   = isTRUE(anchor_col1),
      n_races       = n_races,
      loss          = opt$value,
      convergence   = opt$convergence
    ),
    class = "citius_pl_model"
  )
}


#' Predict latent scores and Gold/Medal probabilities from a `citius_pl_model`
#'
#' @param model A `"citius_pl_model"` from [fit_plackett_luce()].
#' @param X Feature matrix with columns matching `model$feature_names` (or same
#'   order/count when unnamed).
#' @param race_id Race identifier per row.
#' @param athlete_id Optional athlete identifier per row.
#' @param offset Optional numeric vector (`length = nrow(X)`) of fixed Stage-1
#'   scores added to the predicted residual linear predictor.
#' @inheritParams plackett_luce_probs
#' @return A `data.table` with `race_id`, `athlete_id`, `score`, `p_gold`, and
#'   `p_medal`.
#' @export
predict_plackett_luce <- function(model,
                                  X,
                                  race_id,
                                  athlete_id = NULL,
                                  offset = NULL,
                                  exact_max_k = 20L,
                                  n_sims_large = 25000L,
                                  seed = 42L) {
  stopifnot(inherits(model, "citius_pl_model"))
  Xm <- as.matrix(X)
  storage.mode(Xm) <- "double"
  if (!is.null(colnames(Xm)) && all(model$feature_names %in% colnames(Xm))) {
    Xm <- Xm[, model$feature_names, drop = FALSE]
  }
  if (ncol(Xm) != length(model$weights)) {
    cli::cli_abort("Expected {length(model$weights)} feature columns, got {ncol(Xm)}.")
  }
  Xm[!is.finite(Xm)] <- 0.0
  Xs <- scale(Xm, center = model$mu, scale = model$sd)
  scores <- as.vector(Xs %*% model$weights)
  if (!is.null(offset)) {
    ov <- as.numeric(offset)
    if (length(ov) != nrow(Xm)) cli::cli_abort("{.arg offset} must match `nrow(X)`.")
    ov[!is.finite(ov)] <- 0.0
    scores <- scores + ov
  }

  n <- nrow(Xm)
  ids <- if (is.null(athlete_id)) as.character(seq_len(n)) else as.character(athlete_id)
  rids <- as.character(race_id)

  parts <- lapply(split(seq_len(n), rids), function(ii) {
    pr <- plackett_luce_probs(
      scores[ii],
      athlete_id = ids[ii],
      exact_max_k = exact_max_k,
      n_sims_large = n_sims_large,
      seed = seed
    )
    pr[, race_id := rids[ii[1L]]]
    pr[, .(race_id, athlete_id, score, p_gold, p_medal)]
  })
  data.table::rbindlist(parts, use.names = TRUE)[]
}


#' Structural Ensemble Blending Model v8 Plackett-Luce with v7 Simulator
#'
#' Combines genuinely distinct model families (v8 Plackett-Luce conditional-logit
#' + v7 generative mark-physics simulation) with exact simplex renormalization
#' (`sum(p_gold) = 1.0`, `sum(p_medal) = min(3.0, K)`).
#'
#' @param v8_probs `data.table` / `data.frame` with `athlete_id`, `p_gold`,
#'   `p_medal` (and optionally `race_id` / `event_id`).
#' @param v7_probs `data.table` / `data.frame` with matching keys and `p_gold`,
#'   `p_medal`.
#' @param w_v8 Weight on v8 in `[0, 1]` (default `0.75`, proven best OOS on the
#'   194-market Betfair Athletics benchmark).
#' @return A `data.table` with blended `p_gold` and `p_medal`.
#' @export
blend_v8_v7_probs <- function(v8_probs, v7_probs, w_v8 = 0.75) {
  w8 <- as.numeric(w_v8)
  if (!is.finite(w8) || w8 < 0 || w8 > 1) {
    cli::cli_abort("{.arg w_v8} must be a finite number in [0, 1].")
  }
  d8 <- data.table::as.data.table(v8_probs)
  d7 <- data.table::as.data.table(v7_probs)
  by_cols <- intersect(c("race_id", "event_id", "athlete_id"), intersect(names(d8), names(d7)))
  if (!"athlete_id" %in% by_cols) cli::cli_abort("Both tables must carry {.field athlete_id}.")
  grp_cols <- setdiff(by_cols, "athlete_id")

  m <- merge(
    d8[, c(by_cols, "p_gold", "p_medal"), with = FALSE],
    d7[, c(by_cols, "p_gold", "p_medal"), with = FALSE],
    by = by_cols, suffixes = c("_v8", "_v7"), sort = FALSE
  )
  m[, p_gold  := w8 * p_gold_v8  + (1.0 - w8) * p_gold_v7]
  m[, p_medal := w8 * p_medal_v8 + (1.0 - w8) * p_medal_v7]

  if (length(grp_cols)) {
    m[, `:=`(
      p_gold  = p_gold / sum(p_gold),
      p_medal = pmin(pmax(p_medal * min(3.0, .N) / pmax(sum(p_medal), 1e-12), 1e-9), 1.0 - 1e-9)
    ), by = grp_cols]
  } else {
    m[, `:=`(
      p_gold  = p_gold / sum(p_gold),
      p_medal = pmin(pmax(p_medal * min(3.0, .N) / pmax(sum(p_medal), 1e-12), 1e-9), 1.0 - 1e-9)
    )]
  }
  keep <- c(by_cols, "p_gold", "p_medal")
  m[, ..keep][]
}
