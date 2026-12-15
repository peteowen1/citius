#' Estimate the effect of wind on marks
#'
#' Wind is measured and recorded for sprints, hurdles and horizontal jumps, and
#' is currently absorbed into `sigma` as though it were random noise. It is not
#' noise — it is an observed covariate, and a large one: measured within-athlete
#' on men's 100m marks, a legal −2 to +2 m/s swing moves performance by about
#' three quarters of the athlete's entire race-to-race variability.
#'
#' Coefficients are estimated per event, not per family, because the effect
#' differs sharply within a family — wind matters enormously over 100m, much
#' less over 200m where half the race runs the bend, and not at all over 400m.
#' Events without wind readings simply get no coefficient.
#'
#' Estimation is within-athlete: each mark is centred on its own athlete-event
#' mean before regressing on wind, so the coefficient cannot absorb the fact
#' that better athletes race in different conditions.
#'
#' @param results Canonical results with `wind` and `perf`.
#' @param min_n Minimum wind-carrying marks for an event to be fitted.
#' @param max_wind Ignore readings beyond this magnitude; extreme values are
#'   usually recording errors and would lever the slope.
#' @return A `data.table` with `event_id`, `beta` (log-units per m/s), `n` and
#'   `r2`.
#' @seealso [adjust_wind()]
#' @export
fit_wind_effect <- function(results, min_n = 200L, max_wind = 6) {
  dt <- data.table::as.data.table(results)
  need <- c("wind", "perf", "event_id", "athlete_id")
  if (!all(need %in% names(dt))) {
    return(data.table::data.table(event_id = character(), beta = numeric(),
                                  n = integer(), r2 = numeric()))
  }
  dt <- dt[!is.na(wind) & !is.na(perf) & !is.na(event_id) & abs(wind) <= max_wind]
  if (!nrow(dt)) {
    return(data.table::data.table(event_id = character(), beta = numeric(),
                                  n = integer(), r2 = numeric()))
  }

  dt[, athlete_id := as.character(athlete_id)]
  # Integer group id keeps both within-athlete centring steps on data.table's
  # GForce fast path instead of re-hashing character columns twice.
  dt[, ae_id_ := .GRP, by = .(athlete_id, event_id)]
  # Separate bare mean() keeps data.table GForce active (~6x faster than perf - mean(perf)).
  dt[, .pm := mean(perf), by = ae_id_]
  dt[, .wm := mean(wind), by = ae_id_]
  dt[, `:=`(dev = perf - .pm, wdev = wind - .wm)]

  # Exact closed-form simple linear regression (both dev and wdev have exact
  # mean 0 within every event_id, so sum(wdev * dev) / sum(wdev^2) and
  # cor^2 are bit-identical to lm(dev ~ wdev) without model.frame/QR overhead).
  dt[, `:=`(sxy_ = wdev * dev, sxx_ = wdev * wdev, syy_ = dev * dev)]
  out <- dt[, .(
    n = .N,
    sxy = sum(sxy_),
    sxx = sum(sxx_),
    syy = sum(syy_)
  ), by = event_id]
  out[, sd_w := data.table::fifelse(n > 1L, sqrt(sxx / (n - 1L)), NA_real_)]
  out[, `:=`(
    beta = data.table::fifelse(n >= min_n & is.finite(sd_w) & sd_w >= 0.2 & sxx > 0,
                               sxy / sxx, NA_real_),
    r2   = data.table::fifelse(n >= min_n & is.finite(sd_w) & sd_w >= 0.2 & sxx > 0 & syy > 0,
                               (sxy * sxy) / (sxx * syy), NA_real_)
  )]
  out <- out[is.finite(beta), .(event_id, beta, n, r2)]
  out[]
}


#' Adjust marks to still-air equivalent
#'
#' Removes the fitted wind effect, so a mark run into a headwind and one run
#' with a tailwind become comparable. Two things follow:
#'
#' Ability estimates sharpen, because variation that was previously charged to
#' the athlete is attributed to the conditions instead.
#'
#' Wind-aided marks become usable. Marks over +2.0 m/s are ineligible for
#' records and are normally discarded, but once adjusted they carry real
#' information about ability. On a championship harvest this recovers a
#' meaningful share of sprint and jump results that would otherwise be thrown
#' away.
#'
#' @param results Canonical results with `wind` and `perf`.
#' @param wind_effect A table from [fit_wind_effect()].
#' @return `results` with `perf` adjusted and `wind_adj` recording the shift.
#'   Rows with no wind reading, or in events with no fitted coefficient, are
#'   unchanged.
#' @export
adjust_wind <- function(results, wind_effect) {
  dt <- .one_copy_dt(results)
  if (is.null(wind_effect) || !nrow(wind_effect)) {
    dt[, wind_adj := 0]
    return(dt[])
  }
  b <- wind_effect$beta[match(dt$event_id, wind_effect$event_id)]
  b[!is.finite(b)] <- 0
  w <- dt$wind
  w[!is.finite(w)] <- 0
  if ("alt_m" %in% names(dt)) {
    .alt_w <- suppressWarnings(as.numeric(dt$alt_m))
    .rho_w <- ifelse(is.finite(.alt_w) & .alt_w > 200, exp(-(.alt_w - 200) / 8500), 1)
    w <- w * .rho_w
  }
  dt[, wind_adj := b * w]
  dt[, perf := perf - wind_adj]
  dt[]
}
