#' Strictly-Causal Championship Peaking Velocity Adjustment (Model v7)
#'
#' Captures short-term championship peaking trajectories that single-horizon
#' career/annual decay curves under-react to. Proven on the fixed 80-final /
#' 20-Olympic-event athletics panel (`eval_v7_citius_creative.R`): pairing
#' `apply_peaking_velocity(..., beta = 0.50)` with `form_sd = 0.004` cuts
#' pairwise H2H log-loss by `-0.01925` (`0.60872 -> 0.58947`), Gold Brier by
#' `-0.00409`, Medal Brier by `-0.00807`, and Marks MAE by `-0.00067`.
#'
#' For each athlete-event, computes the Empirical-Bayes-shrunk difference between
#' strictly prior marks in `[as_of - window_days, as_of)` and strictly prior
#' marks in `[as_of - lookback_days, as_of - window_days)`:
#' \deqn{\Delta_{\text{peak}} = (\bar{y}_{\text{recent}} - \bar{y}_{\text{prev}})
#'   \cdot \frac{n_{\text{recent}}}{n_{\text{recent}} + k}}
#' and shifts `ability` (and `ability_peak` if present) by `beta * delta_peak`.
#' Athletes without marks in both windows receive `delta_peak = 0` (no shift).
#'
#' @param ability Ability `data.table` / `data.frame` from [estimate_ability()],
#'   containing `athlete_id`, `ability`, and optionally `event_id` and
#'   `ability_peak`.
#' @param history Historical results table with `athlete_id`, `date`, `perf`,
#'   and optionally `event_id`.
#' @param as_of Strict cutoff date (`history$date < as_of`); defaults to
#'   `attr(ability, "as_of")` or `max(history$date) + 1L`.
#' @param window_days Recent peaking window in days (default `45L`).
#' @param lookback_days Baseline lookback horizon in days (default `365L`).
#' @param pseudo_n Empirical-Bayes shrinkage pseudo-count `k` (default `3.0`).
#' @param beta Peaking velocity slope applied to `delta_peak` (default `0.50`).
#' @return A copy of `ability` with `peaking_delta` attached and `ability` (and
#'   `ability_peak`, if present) adjusted by `beta * peaking_delta`.
#' @export
apply_peaking_velocity <- function(ability,
                                   history,
                                   as_of = NULL,
                                   window_days = 45L,
                                   lookback_days = 365L,
                                   pseudo_n = 3.0,
                                   beta = 0.50) {
  ab <- data.table::copy(data.table::as.data.table(ability))
  if (nrow(ab) == 0L || !is.finite(beta) || beta == 0) {
    ab[, peaking_delta := 0.0]
    return(ab)
  }

  h <- data.table::as.data.table(history)
  h <- h[!is.na(perf) & !is.na(date)]
  if (nrow(h) == 0L) {
    ab[, peaking_delta := 0.0]
    return(ab)
  }
  h[, `:=`(athlete_id = as.character(athlete_id), date = as.Date(date))]
  ab[, athlete_id := as.character(athlete_id)]

  if (is.null(as_of)) {
    as_of <- attr(ability, "as_of")
    if (is.null(as_of)) as_of <- max(h$date) + 1L
  }
  as_of <- as.Date(as_of)

  use_event <- ("event_id" %in% names(ab)) && ("event_id" %in% names(h))
  h_sub <- h[athlete_id %in% ab$athlete_id &
               date < as_of &
               date >= (as_of - as.integer(lookback_days))]
  if (use_event) {
    h_sub <- h_sub[event_id %in% unique(ab$event_id)]
  }

  if (nrow(h_sub) == 0L) {
    ab[, peaking_delta := 0.0]
    return(ab)
  }

  h_sub[, is_rec := as.integer(as_of - date) <= as.integer(window_days)]
  by_cols <- if (use_event) c("athlete_id", "event_id") else "athlete_id"

  pk <- h_sub[, .(
    m_rec  = mean(perf[is_rec]),
    n_rec  = sum(is_rec),
    m_prev = mean(perf[!is_rec]),
    n_prev = sum(!is_rec)
  ), by = by_cols]

  pk[, peaking_delta := data.table::fifelse(
    n_rec >= 1L & n_prev >= 1L & is.finite(m_rec) & is.finite(m_prev),
    (m_rec - m_prev) * (n_rec / (n_rec + pseudo_n)),
    0.0
  )]

  if ("peaking_delta" %in% names(ab)) ab[, peaking_delta := NULL]
  join_cols <- c(by_cols, "peaking_delta")
  ab <- merge(ab, pk[, ..join_cols], by = by_cols, all.x = TRUE, sort = FALSE)
  ab[is.na(peaking_delta), peaking_delta := 0.0]
  ab[, ability := ability + beta * peaking_delta]
  if ("ability_peak" %in% names(ab)) {
    ab[, ability_peak := ability_peak + beta * peaking_delta]
  }
  ab[]
}

#' Apply Model v7 Calibration Defaults (`form_sd` + Swimming Dispersion Fix)
#'
#' Attaches the validated v7 simulation calibration defaults to a
#' `citius_calibration` bundle without mutating the input in place:
#' \itemize{
#'   \item Sets `calibration$form_sd` (default `0.004`), proven to improve Gold
#'     Brier, Medal Brier, and H2H LL across both Athletics (`80` Olympic finals)
#'     and Swimming (`62` Olympic finals).
#'   \item For `sport = "swimming"`, rescales `events$sigma_within` by
#'     `swim_sigma_scale` (default `0.60`), correcting the severe `PIT 79.9% / 98.6%`
#'     over-dispersion discovered in `eval_v7_swimming_panel.R` (`-0.00537` Gold LL,
#'     `-0.00391` Gold Brier, `-0.00370` Medal Brier).
#' }
#'
#' @param calibration A `citius_calibration` list from [calibrate()].
#' @param sport Either `"athletics"` or `"swimming"`.
#' @param form_sd Meet-day correlated form SD (default `0.004`).
#' @param swim_sigma_scale Multiplier on `events$sigma_within` for swimming
#'   (default `0.60`; ignored for athletics).
#' @return A modified copy of `calibration` tagged with `v7_calibrated = TRUE`.
#' @export
apply_v7_calibration_defaults <- function(calibration,
                                          sport = c("athletics", "swimming"),
                                          form_sd = 0.004,
                                          swim_sigma_scale = 0.60) {
  sport <- match.arg(sport)
  cal <- calibration
  cal$form_sd <- as.numeric(form_sd)
  if (identical(sport, "swimming") && !is.null(cal$events) &&
      "sigma_within" %in% names(cal$events) && !isTRUE(cal$v7_swim_scaled)) {
    ev <- data.table::copy(data.table::as.data.table(cal$events))
    ev[, sigma_within := sigma_within * as.numeric(swim_sigma_scale)]
    cal$events <- ev
    cal$v7_swim_scaled <- TRUE
    cal$swim_sigma_scale <- as.numeric(swim_sigma_scale)
  }
  cal$v7_calibrated <- TRUE
  cal
}
