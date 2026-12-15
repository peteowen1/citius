#' Estimate how performance varies with age
#'
#' Fits a smooth age curve per event family from *within-athlete* variation.
#' Each performance is first centred on its own athlete-event mean, which
#' removes ability entirely; what remains is how far above or below their own
#' career level an athlete performed at each age. The curve is therefore
#' identified the same way a fixed-effects panel model is — from athletes being
#' observed at several ages, never from comparing a 20-year-old to a 30-year-old.
#'
#' That distinction is the whole point. Comparing across athletes would measure
#' which ages elite athletes happen to be, not what ageing does to a given
#' athlete: sprinters who are still competing at 34 are a heavily selected
#' group, and a cross-sectional curve would read their survivorship as
#' longevity.
#'
#' Curves are fitted per family rather than per event because peak ages differ
#' far more between sprinting, distance running and throwing than between the
#' 100m and the 200m, and pooling buys the smoother a great deal of data.
#'
#' @param results Canonical results with an `age` column (and optionally `date`
#'   for calendar-year period-shock control when `method = "difference"`).
#' @param min_results Minimum results (or year-on-year pairs for
#'   `method = "difference"`) for a family to be fitted.
#' @param k Basis dimension for the age smooth (used by `method = "centred"`).
#' @param min_density Minimum share of a family's results that must fall within
#'   a year of an age for that age to be eligible as the peak. Guards against
#'   the smoother's drift across the sparse tail being read as a late peak.
#' @param method `"difference"` (default) fits year-on-year within-athlete
#'   changes and integrates them; `"centred"` subtracts each athlete-event mean
#'   and fits a GAM directly.
#' @param period_fe Logical; when `TRUE` (default) and `method = "difference"`,
#'   controls for within-athlete calendar-year period shocks (e.g., 2017-2023
#'   carbon-plated super-shoes in road running) via sparse L1-penalized
#'   year-to-year transition effects whenever multiple birth cohorts are present.
#' @param concave Logical; when `TRUE` (default) and `method = "difference"`,
#'   constrains the integrated aging curve to be smooth and concave
#'   (monotonically non-increasing slope with age).
#' @param lambda_period Smooth-L1 penalty weight (on standardized slope scale)
#'   on calendar-year period shocks.
#' @param lambda_d2 Second-difference smoothness penalty on knot slopes.
#' @param lambda_d1 First-difference smoothness penalty on knot slopes.
#' @return An object of class `citius_aging`: per-family fitted curves, the age
#'   at which each family peaks, the plateau around it, and (for difference fits
#'   with period control) `period_effects`.
#' @seealso [age_adjustment()] and [project_ability()] to apply it.
#' @export
fit_aging_curve <- function(results, min_results = 200L, k = 6,
                            min_density = 0.01,
                            method = c("difference", "centred"),
                            period_fe = TRUE,
                            concave = TRUE,
                            lambda_period = 0.006,
                            lambda_d2 = 0.05,
                            lambda_d1 = 0.005) {
  method <- match.arg(method)
  if (identical(method, "difference")) {
    return(.fit_aging_difference(
      results, min_results = min_results, k = k,
      min_density = min_density,
      period_fe = period_fe,
      concave = concave,
      lambda_period = lambda_period,
      lambda_d2 = lambda_d2,
      lambda_d1 = lambda_d1
    ))
  }
  if (!requireNamespace("mgcv", quietly = TRUE)) {
    cli::cli_abort("{.pkg mgcv} is required to fit centred aging curves.")
  }
  dt <- data.table::as.data.table(results)
  dt <- dt[!is.na(perf) & !is.na(age) & is.finite(age) & age > 10 & age < 50]
  if (!nrow(dt)) return(.empty_aging())

  # Drop any pre-existing `family` before merging. Otherwise the join creates
  # family.x/family.y, the NSE below falls through to stats::family, and the
  # error is "cannot coerce type 'closure'" - which points nowhere near the
  # cause. Callers reusing enriched data hit this easily.
  if ("family" %in% names(dt)) dt[, family := NULL]
  reg <- .citius_event_registry[, c("event_id", "family")]
  dt <- merge(dt, reg, by = "event_id", all.x = TRUE, sort = FALSE)
  dt <- dt[!is.na(family)]

  # Centre within athlete-event: removes ability, leaves the age pattern.
  dt[, athlete_id := as.character(athlete_id)]
  dt[, dev := perf - mean(perf), by = .(athlete_id, event_id)]
  # Only athletes seen at more than one age carry information about ageing.
  dt[, n_ages := data.table::uniqueN(round(age)), by = .(athlete_id, event_id)]
  dt <- dt[n_ages >= 2L]
  if (!nrow(dt)) return(.empty_aging())

  fams <- dt[, .N, by = family][N >= min_results]$family
  if (!length(fams)) return(.empty_aging())

  curves <- lapply(fams, function(f) {
    sub <- dt[family == f]
    kk <- min(k, max(3L, data.table::uniqueN(round(sub$age)) - 1L))
    fit <- try(mgcv::gam(dev ~ s(age, k = kk), data = sub), silent = TRUE)
    if (inherits(fit, "try-error")) return(NULL)

    grid <- data.frame(age = seq(min(sub$age), max(sub$age), length.out = 200))
    grid$effect <- as.numeric(stats::predict(fit, newdata = grid))

    # Peak search is restricted to ages the data actually supports. Age curves
    # are close to flat across the plateau, so an unrestricted `which.max`
    # latches onto smoother drift in the sparse tail: on a real harvest that put
    # the middle-distance peak at 37 (three observations) and road running at 49
    # (one). Support is defined by local density rather than a fixed age
    # window, so it adapts to each family's data.
    density <- vapply(grid$age, function(a) sum(abs(sub$age - a) < 1), numeric(1))
    supported <- density >= max(min_density * nrow(sub), 10)
    if (!any(supported)) supported <- rep(TRUE, nrow(grid))

    peak_idx <- which(supported)[which.max(grid$effect[supported])]
    grid$effect <- grid$effect - grid$effect[peak_idx]

    # The plateau: ages performing within a whisker of peak. Reported because a
    # single "peak age" implies a precision these curves do not have.
    near <- supported & grid$effect > -0.002
    sup_ages <- grid$age[supported]

    # A peak sitting on the edge of the supported range is not a peak: the curve
    # was still rising where the data ran out, so the maximum is an artefact of
    # where observation stopped rather than of physiology. Families in this
    # state are flagged rather than silently reported, because their curve
    # cannot distinguish "peaks here" from "we stopped looking here".
    peak_interior <- grid$age[peak_idx] > min(sup_ages) + 0.5 &&
      grid$age[peak_idx] < max(sup_ages) - 0.5

    data.table::data.table(
      family = f, age = grid$age, effect = grid$effect,
      supported = supported,
      peak_age = grid$age[peak_idx],
      peak_identified = peak_interior,
      plateau_lo = if (any(near)) min(grid$age[near]) else NA_real_,
      plateau_hi = if (any(near)) max(grid$age[near]) else NA_real_,
      n = nrow(sub))
  })

  curves <- data.table::rbindlist(Filter(Negate(is.null), curves))
  if (!nrow(curves)) return(.empty_aging())

  peaks <- unique(curves[, .(family, peak_age, peak_identified,
                             plateau_lo, plateau_hi, n)])
  unident <- peaks[peak_identified == FALSE]$family
  if (length(unident)) {
    cli::cli_warn(c(
      "Peak age not identified for {.val {unident}}: the curve was still rising where the data ran out.",
      i = "Treat {.field peak_age} for {length(unident)} famil{?y/ies} as a lower bound, not an estimate."
    ))
  }
  structure(list(curves = curves[], peaks = peaks[]), class = "citius_aging")
}

#' @keywords internal
#' @noRd
.empty_aging <- function() {
  structure(list(
    curves = data.table::data.table(family = character(), age = numeric(),
                                    effect = numeric(), peak_age = numeric(),
                                    n = integer()),
    peaks = data.table::data.table(family = character(), peak_age = numeric(),
                                   peak_identified = logical(),
                                   plateau_lo = numeric(), plateau_hi = numeric(),
                                   n = integer()),
    period_effects = data.table::data.table(family = character(),
                                            year = integer(),
                                            delta = numeric(),
                                            cumulative = numeric())
  ), class = "citius_aging")
}

#' @export
print.citius_aging <- function(x, ...) {
  cli::cli_h3("citius aging curves")
  if (!nrow(x$peaks)) {
    cli::cli_text("No families fitted.")
    return(invisible(x))
  }
  print(x$peaks[order(peak_age)])
  invisible(x)
}


#' Age effect on performance, on the log performance scale
#'
#' Returns how much better or worse an athlete of a given age performs relative
#' to that family's peak age. Values are zero at peak and negative away from it.
#'
#' @param age Numeric vector of ages in years.
#' @param event_id Canonical event ids, recycled against `age`.
#' @param aging A `citius_aging` from [fit_aging_curve()].
#' @return Numeric vector of adjustments; `0` where no curve is available, so an
#'   unfitted family degrades to no age correction rather than a guessed one.
#' @export
age_adjustment <- function(age, event_id, aging) {
  n <- max(length(age), length(event_id))
  age <- rep_len(as.numeric(age), n)
  event_id <- rep_len(as.character(event_id), n)
  out <- rep(0, n)
  if (is.null(aging) || !inherits(aging, "citius_aging") || !nrow(aging$curves)) {
    return(out)
  }

  reg <- .citius_event_registry
  family <- reg$family[match(event_id, reg$event_id)]

  for (f in unique(stats::na.omit(family))) {
    cv <- aging$curves[family == f]
    if (!nrow(cv)) next
    cv <- cv[order(age)]
    idx <- which(family == f & is.finite(age))
    if (!length(idx)) next
    a_out <- age[idx]
    y_out <- stats::approx(cv$age, cv$effect, xout = a_out, rule = 2)$y
    a_max <- max(cv$age)
    above <- a_out > a_max
    if (any(above) && nrow(cv) >= 2L) {
      # Smooth linear extrapolation of the terminal post-peak decline slope
      # instead of clamping flat at the upper grid endpoint (~40-50).
      pk <- if ("peak_age" %in% names(cv) && is.finite(cv$peak_age[1])) {
        cv$peak_age[1]
      } else {
        cv$age[which.max(cv$effect)]
      }
      tail_cv <- cv[age >= max(pk, a_max - 5)]
      if (nrow(tail_cv) < 2L) tail_cv <- utils::tail(cv, 2L)
      dx <- tail_cv$age - mean(tail_cv$age)
      denom <- sum(dx^2)
      slope_hi <- if (denom > 0) sum(dx * (tail_cv$effect - mean(tail_cv$effect))) / denom else 0
      # Never extrapolate upward beyond the fitted upper age endpoint.
      slope_hi <- min(0, slope_hi)
      e_max <- cv$effect[nrow(cv)]
      y_out[above] <- e_max + slope_hi * (a_out[above] - a_max)
    }
    out[idx] <- y_out
  }
  out
}


#' Project an ability estimate to a target age and/or date
#'
#' Ability estimated from a career history reflects the ages and dates at which
#' those performances happened. Predicting a Games or rating an athlete `as_of`
#' a target date asks what the athlete is capable of *then*:
#'
#' - `method = "age"` (default, legacy behaviour) applies the pure additive age
#'   delta \eqn{\alpha_{\text{age}} (\mu(\text{age}_{\text{now}}) - \mu(\text{age}_{\text{ref}}))}
#'   scaled by `(1 - shrinkage)` when `shrinkage` is present.
#' - `method = "hybrid_ou_age"` implements the out-of-sample validated
#'   **M6_Hybrid_OU_Age** projection: additive age delta combined with
#'   Ornstein-Uhlenbeck (OU) mean reversion toward replacement level
#'   \eqn{\theta_{\text{repl}} = \text{prior\_mu} + \mu_{\text{repl}, z} \cdot \sigma_{\text{between}}}
#'   over inactivity time \eqn{\Delta t = (\text{as\_of} - \text{last\_date}) / 365.25}:
#'   \deqn{\theta_{\text{proj}} = \theta_{\text{repl}} + (\theta - \theta_{\text{repl}}) \exp\!\left(-\frac{\max(0, \Delta t - g)}{\tau}\right) + \alpha_{\text{age}} (1 - s) \bigl(\mu(\text{age}_{\text{now}}) - \mu(\text{age}_{\text{ref}})\bigr).}
#'
#' @param ability A `data.table` from [estimate_ability()]. For `method = "age"`,
#'   requires `age_now`, `age_ref` and `event_id`. For `method = "hybrid_ou_age"`,
#'   requires `ability` and `event_id`; rows with finite `age_now` & `age_ref`
#'   receive the age shift (`0` otherwise), and rows with finite inactivity time
#'   (from `as_of` + `last_date`, or `dt_days` / `gap_days`) plus `prior_mu` and
#'   `sigma_between` (or `sigma`) receive OU reversion.
#' @param aging A `citius_aging` from [fit_aging_curve()].
#' @param max_shift Shift size, on the log performance scale, beyond which an
#'   `age_shift` is reported as suspicious. Not a clamp — the shift is still
#'   applied — but a warning names the usual cause (an `age_ref` that is a
#'   career mean rather than the weighted mean from [estimate_ability()]).
#' @param method `"age"` (default, pure aging projection) or `"hybrid_ou_age"`
#'   (M6_Hybrid_OU_Age: additive age delta + OU inactivity reversion).
#' @param alpha_age Multiplier on the age-curve delta. Defaults to `1` for
#'   `method = "age"` and `0.7226` for `method = "hybrid_ou_age"`.
#' @param as_of Target `Date` for computing inactivity gap `as_of - last_date`.
#'   Used when `ou_tau` is finite.
#' @param ou_tau OU reversion time constant in years. Defaults to `Inf` (off)
#'   for `method = "age"` and `40.4694` years for `method = "hybrid_ou_age"`.
#' @param ou_grace Inactivity grace period in years before OU reversion starts.
#'   Defaults to `0` for `method = "age"` and `0.0057` years for
#'   `method = "hybrid_ou_age"`.
#' @param ou_mu_repl_z Replacement level in event standard deviations relative
#'   to `prior_mu`. Defaults to `-0.3118`.
#' @return `ability` with `ability` updated and `age_shift` recording the aging
#'   adjustment (plus `ou_shift` when OU reversion is active or
#'   `method = "hybrid_ou_age"`).
#' @export
project_ability <- function(ability, aging, max_shift = 0.05,
                            method = c("age", "hybrid_ou_age"),
                            alpha_age = NULL,
                            as_of = NULL,
                            ou_tau = NULL,
                            ou_grace = NULL,
                            ou_mu_repl_z = NULL) {
  method <- match.arg(method)
  ab <- .one_copy_dt(ability)

  is_hybrid <- identical(method, "hybrid_ou_age")
  alpha_age <- if (is.null(alpha_age)) if (is_hybrid) 0.7226 else 1 else as.numeric(alpha_age)
  ou_tau <- if (is.null(ou_tau)) if (is_hybrid) 40.4694 else Inf else as.numeric(ou_tau)
  ou_grace <- if (is.null(ou_grace)) if (is_hybrid) 0.0057 else 0 else as.numeric(ou_grace)
  ou_mu_repl_z <- if (is.null(ou_mu_repl_z)) -0.3118 else as.numeric(ou_mu_repl_z)

  req <- if (is_hybrid) c("ability", "event_id") else c("age_now", "age_ref", "event_id")
  missing <- setdiff(req, names(ab))
  if (length(missing)) {
    cli::cli_abort("{.arg ability} is missing required column{?s}: {.field {missing}}.")
  }

  # Additive age delta on rows with finite age_now and age_ref only (never let
  # age_adjustment(NA) == 0 subtract a finite age_adjustment(age_ref)).
  # When hybrid_ou_age is called with as_of and date_ref (from estimate_ability)
  # but without an explicit age_now column, derive causal target age directly
  # as age_ref + (as_of - date_ref) / 365.25.
  ab[, age_shift := 0]
  .age_now_vec <- if ("age_now" %in% names(ab)) {
    as.numeric(ab$age_now)
  } else if (is_hybrid && !is.null(as_of) && all(c("age_ref", "date_ref") %in% names(ab))) {
    as.numeric(ab$age_ref) + as.numeric(as.Date(as_of) - as.Date(ab$date_ref)) / 365.25
  } else {
    NULL
  }
  if (!is.null(.age_now_vec) && "age_ref" %in% names(ab)) {
    has_age <- is.finite(.age_now_vec) & is.finite(ab$age_ref)
    if (any(has_age)) {
      ab[has_age, age_shift := alpha_age * (
        age_adjustment(.age_now_vec[has_age], event_id, aging) -
          age_adjustment(age_ref, event_id, aging)
      )]
    }
  }

  # Scale the age projection by how much of the estimate is actually about this
  # athlete. When ability has been shrunk most of the way to the event mean,
  # the number being projected is largely the event mean, and ageing an event
  # mean is meaningless. Without this, athletes with almost no recent evidence
  # get a full ageing correction applied to a population average — which was
  # enough to put sprinters at the top of the triple jump.
  if ("shrinkage" %in% names(ab)) {
    ab[is.finite(shrinkage), age_shift := age_shift * (1 - shrinkage)]
  }

  # Ornstein-Uhlenbeck (OU) reversion toward replacement level over inactivity.
  use_ou <- is.finite(ou_tau) && ou_tau > 0
  ou_shift_vec <- rep(0, nrow(ab))
  if (use_ou) {
    dt_yr <- rep(NA_real_, nrow(ab))
    if (!is.null(as_of) && "last_date" %in% names(ab)) {
      dt_yr <- pmax(0, as.numeric(as.Date(as_of) - as.Date(ab$last_date))) / 365.25
    } else if ("dt_days" %in% names(ab)) {
      dt_yr <- pmax(0, as.numeric(ab$dt_days)) / 365.25
    } else if ("gap_days" %in% names(ab)) {
      dt_yr <- pmax(0, as.numeric(ab$gap_days)) / 365.25
    } else if (is_hybrid) {
      cli::cli_warn(c(
        "{.code method = \"hybrid_ou_age\"} requested without {.arg as_of} + {.field last_date} (or {.field dt_days}/{.field gap_days}).",
        i = "OU inactivity reversion skipped ({.field ou_shift} = 0)."
      ))
    }

    mu0 <- if ("prior_mu" %in% names(ab)) as.numeric(ab$prior_mu) else rep(NA_real_, nrow(ab))
    sd_ev <- if ("sigma_between" %in% names(ab)) {
      as.numeric(ab$sigma_between)
    } else if ("sigma" %in% names(ab)) {
      as.numeric(ab$sigma)
    } else {
      rep(NA_real_, nrow(ab))
    }
    if ("sigma" %in% names(ab)) {
      bad_sd <- !is.finite(sd_ev) | sd_ev <= 0
      if (any(bad_sd)) sd_ev[bad_sd] <- as.numeric(ab$sigma)[bad_sd]
    }

    mu_repl <- mu0 + ou_mu_repl_z * sd_ev
    ok_ou <- is.finite(dt_yr) & is.finite(ab$ability) & is.finite(mu_repl)
    if (any(ok_ou)) {
      u <- pmax(0, dt_yr[ok_ou] - ou_grace)
      kp <- exp(-u / ou_tau)
      ou_shift_vec[ok_ou] <- (mu_repl[ok_ou] - ab$ability[ok_ou]) * (1 - kp)
    }
  }

  # A large shift means `age_ref` is not the age the estimate actually
  # represents. The usual cause is passing an unweighted career-mean age: an
  # athlete with a long junior record averages out around 19, so the full
  # junior-to-peak improvement gets applied on top of an estimate that already
  # reflects current form. That double-counts ageing and inflates young
  # athletes enormously — in one real case pushing a sprinter's projection
  # faster than his personal best. `age_ref` should come from
  # [estimate_ability()], which computes it under the same weights.
  big <- ab[is.finite(age_shift) & abs(age_shift) > max_shift]
  if (nrow(big)) {
    cli::cli_warn(c(
      "{nrow(big)} projection{?s} shift ability by more than {round(100 * max_shift)}%.",
      i = "Check {.field age_ref} is the weighted mean age from {.fn estimate_ability}, not a career mean.",
      i = "Largest: {round(100 * (exp(max(abs(big$age_shift))) - 1), 1)}%."
    ), .frequency = "once", .frequency_id = "citius_big_age_shift")
  }

  if (is_hybrid || use_ou) {
    ab[, ou_shift := ou_shift_vec]
    ab[, ability := ability + ou_shift + age_shift]
    if ("ability_peak" %in% names(ab)) {
      # Damp/cap large age extrapolations on ability_peak so steep junior-curve
      # projections do not over-inflate win probabilities in championship finals.
      .age_peak <- pmin(pmax(0.5 * ab$age_shift, -0.015), 0.015)
      ab[, ability_peak := ability_peak + ou_shift + .age_peak]
    }
  } else {
    ab[, ability := ability + age_shift]
    if ("ability_peak" %in% names(ab)) {
      ab[, ability_peak := ability_peak + age_shift]
    }
  }
  ab[]
}

#' Aging curve by first differences (Two-Way FE + smooth concave)
#'
#' The `"centred"` method subtracts each athlete-event mean and smooths the
#' deviation against age. That is a fixed-effects estimator on an **unbalanced
#' panel**, and the deviation at a given age depends on how much of the athlete's
#' career was observed: a sprinter seen only at 17-19 has a career mean that *is*
#' their junior level, so their deviation at 18 is near zero, while one seen
#' 17-30 has a mean including their peak and sits far below it.
#'
#' This method instead fits the **year-on-year change** against age and
#' integrates it. Differencing removes the athlete's level entirely, so career
#' span cannot bias it. The season aggregate is the **median**, not the best: a
#' season best improves purely from taking more attempts, and race counts fall
#' with age, which would otherwise masquerade as decline.
#'
#' To prevent calendar-year era shifts (such as 2017-2023 carbon-plated
#' super-shoes in road running, which previously pushed the unconstrained road
#' peak to 46.5 with `peak_identified = FALSE`) from masquerading as biological
#' improvement in older athletes, `period_fe = TRUE` jointly estimates sparse
#' L1-penalized year-to-year transition shocks whenever multiple birth cohorts
#' are observed. `concave = TRUE` enforces a smooth, monotonically
#' non-increasing slope with age via L-BFGS-B on precomputed Gram matrices.
#'
#' @keywords internal
#' @noRd
.fit_aging_difference <- function(results, min_results = 200L, k = 8,
                                  min_density = 0.005,
                                  period_fe = TRUE,
                                  concave = TRUE,
                                  lambda_period = 0.006,
                                  lambda_d2 = 0.05,
                                  lambda_d1 = 0.005) {
  dt <- data.table::as.data.table(results)
  need <- c("athlete_id", "event_id", "perf", "age")
  miss <- setdiff(need, names(dt))
  if (length(miss)) {
    cli::cli_abort("{.arg results} is missing {.field {miss}}.")
  }
  dt <- dt[!is.na(perf) & is.finite(perf) & !is.na(event_id) &
             !is.na(age) & is.finite(age) & age > 10 & age < 55]
  if (!nrow(dt)) return(.empty_aging())

  if ("family" %in% names(dt)) dt[, family := NULL]
  reg <- .citius_event_registry[, c("event_id", "family")]
  dt[, family := reg$family[match(event_id, reg$event_id)]]
  dt <- dt[!is.na(family)]
  if (!nrow(dt)) return(.empty_aging())

  dt[, athlete_id := as.character(athlete_id)]
  # Seasons are indexed by AGE, not calendar year. Age is what the curve is
  # about, and it does not depend on the feed carrying usable dates -- a caller
  # whose data spans many ages within one calendar year (synthetic fixtures do
  # exactly this) would otherwise collapse to a single season and form no pairs.
  dt[, .yr := round(age)]

  has_date <- "date" %in% names(dt) && any(!is.na(dt$date))
  if (has_date) {
    d_col <- dt$date
    if (!inherits(d_col, "Date") && !inherits(d_col, "IDate")) {
      d_col <- suppressWarnings(as.Date(d_col))
    }
    dt[, .cal_yr := as.numeric(data.table::year(d_col))]
    # Bare median()/mean() keeps data.table GForce enabled (~30x faster on 3.7M rows).
    y <- dt[, .(perf = median(perf), age = mean(age),
                .cal_yr = median(.cal_yr, na.rm = TRUE)),
            by = c("athlete_id", "event_id", "family", ".yr")]
    y[, .cal_yr := as.integer(round(.cal_yr))]
  } else {
    y <- dt[, .(perf = median(perf), age = mean(age)),
            by = c("athlete_id", "event_id", "family", ".yr")]
    y[, .cal_yr := NA_integer_]
  }

  data.table::setorderv(y, c("athlete_id", "event_id", ".yr"))
  n_y <- nrow(y)
  if (n_y < 2L) return(.empty_aging())
  same <- c(
    FALSE,
    y$athlete_id[-1L] == y$athlete_id[-n_y] &
      y$event_id[-1L] == y$event_id[-n_y]
  )
  y[, `:=`(
    .d = data.table::fifelse(same, perf - data.table::shift(perf), NA_real_),
    .da = data.table::fifelse(same, age - data.table::shift(age), NA_real_),
    .a0 = data.table::fifelse(same, data.table::shift(age), NA_real_),
    .y1 = data.table::fifelse(same, data.table::shift(.cal_yr), NA_integer_),
    .y2 = .cal_yr
  )]
  d <- y[is.finite(.d) & .da > 0.5 & .da < 2.2]
  if (!nrow(d)) return(.empty_aging())
  d[, .slope := .d / .da]
  d[, .amid := .a0 + .da / 2]

  # Winsorize extreme outlier slopes (e.g., corrupted marks) at +/-6 MAD per family.
  d[, .sd_s := stats::mad(.slope, na.rm = TRUE), by = family]
  d[is.finite(.sd_s) & .sd_s > 0, .slope := pmax(pmin(.slope, 6 * .sd_s), -6 * .sd_s)]
  d[, .sd_s := NULL]

  fams <- d[, .N, by = family][N >= min_results]$family
  if (!length(fams)) return(.empty_aging())

  eps_l1 <- 0.01
  lambda_l2_period <- 0.001

  fits <- lapply(fams, function(f) {
    sub <- d[family == f]
    a_arr <- sub$.amid
    y_arr <- sub$.slope
    da_arr <- sub$.da
    n_obs <- length(y_arr)
    if (n_obs < 10L) return(NULL)

    a_lo <- max(min(a_arr), stats::quantile(a_arr, 0.005, names = FALSE))
    a_hi <- min(max(a_arr), stats::quantile(a_arr, 0.995, names = FALSE))
    if (!is.finite(a_lo) || !is.finite(a_hi) || a_hi <= a_lo + 1e-6) return(NULL)

    scale_y <- stats::sd(y_arr)
    if (!is.finite(scale_y) || scale_y <= 1e-12) scale_y <- 1.0
    y_std <- y_arr / scale_y

    # Piecewise-linear knot grid for slope s(age) (integrated -> smooth piecewise-quadratic)
    if (a_hi - a_lo >= 16) {
      knots <- seq(a_lo, a_hi, length.out = 10L)
    } else {
      n_k <- max(4L, min(8L, as.integer(round((a_hi - a_lo) / 2)) + 1L))
      knots <- seq(a_lo, a_hi, length.out = n_k)
    }
    m <- length(knots)

    W <- matrix(0.0, nrow = n_obs, ncol = m)
    idx_seg <- findInterval(a_arr, knots, rightmost.closed = TRUE, all.inside = FALSE)
    below <- idx_seg < 1L
    above <- idx_seg >= m
    mid <- !below & !above
    if (any(below)) W[below, 1L] <- 1.0
    if (any(above)) W[above, m] <- 1.0
    if (any(mid)) {
      j <- idx_seg[mid]
      frac <- (a_arr[mid] - knots[j]) / (knots[j + 1L] - knots[j])
      rows_m <- which(mid)
      W[cbind(rows_m, j)] <- 1.0 - frac
      W[cbind(rows_m, j + 1L)] <- frac
    }

    # Calendar-year period-shock control: only identifiable when multiple birth
    # cohorts are observed (sd(age - year) >= 1) and enough year-to-year transitions exist.
    use_period <- isTRUE(period_fe) && has_date
    step_yrs <- integer(0)
    n_py <- 0L
    if (use_period) {
      ok_yr <- !is.na(sub$.y1) & !is.na(sub$.y2) & sub$.y2 > sub$.y1
      cohort_sd <- stats::sd(sub$age[ok_yr] - sub$.y2[ok_yr], na.rm = TRUE)
      if (sum(ok_yr) >= 50L && is.finite(cohort_sd) && cohort_sd >= 1.0) {
        yr_min <- min(sub$.y1[ok_yr])
        yr_max <- max(sub$.y2[ok_yr])
        if (yr_max - yr_min >= 2L) {
          cand_yrs <- (yr_min + 1L):yr_max
          P_mat <- matrix(0.0, nrow = n_obs, ncol = length(cand_yrs))
          for (kk in seq_along(cand_yrs)) {
            yk <- cand_yrs[kk]
            hit <- ok_yr & sub$.y1 < yk & sub$.y2 >= yk
            if (any(hit)) P_mat[hit, kk] <- 1.0 / da_arr[hit]
          }
          nz <- colSums(P_mat > 0) >= 15L
          if (sum(nz) >= 2L) {
            step_yrs <- cand_yrs[nz]
            P_mat <- P_mat[, nz, drop = FALSE]
            n_py <- ncol(P_mat)
          }
        }
      }
    }

    X <- if (n_py > 0L) cbind(W, P_mat) else W
    G <- crossprod(X) / n_obs
    b <- as.numeric(crossprod(X, y_std)) / n_obs
    y2_mean <- mean(y_std^2)

    D1 <- diff(diag(m))
    D2 <- diff(D1)
    H_base <- G
    H_base[1:m, 1:m] <- H_base[1:m, 1:m] +
      lambda_d2 * crossprod(D2) + lambda_d1 * crossprod(D1)
    if (n_py > 0L) {
      idx_p <- (m + 1L):(m + n_py)
      H_base[idx_p, idx_p] <- H_base[idx_p, idx_p] + lambda_l2_period * diag(n_py)
    }

    if (isTRUE(concave) || n_py > 0L) {
      if (isTRUE(concave)) {
        L_mat <- matrix(0.0, nrow = m, ncol = m)
        L_mat[, 1L] <- 1.0
        if (m >= 2L) {
          for (jj in 2L:m) L_mat[jj:m, jj] <- -1.0
        }
        A <- diag(m + n_py)
        A[1:m, 1:m] <- L_mat
        lower <- c(-Inf, rep(0.0, m - 1L), rep(-Inf, n_py))
        x0 <- c(0.5, rep(0.1, m - 1L), rep(0.0, n_py))
      } else {
        A <- diag(m + n_py)
        lower <- rep(-Inf, m + n_py)
        x0 <- rep(0.0, m + n_py)
      }

      H_th <- crossprod(A, H_base %*% A)
      b_th <- as.numeric(crossprod(A, b))

      fn <- function(th) {
        val <- as.numeric(y2_mean - 2 * sum(b_th * th) + crossprod(th, H_th %*% th))
        if (n_py > 0L && lambda_period > 0) {
          del <- th[(m + 1L):(m + n_py)]
          val <- val + lambda_period * sum(sqrt(del^2 + eps_l1^2) - eps_l1)
        }
        val
      }
      gr <- function(th) {
        g <- as.numeric(2 * (H_th %*% th - b_th))
        if (n_py > 0L && lambda_period > 0) {
          idx <- (m + 1L):(m + n_py)
          del <- th[idx]
          g[idx] <- g[idx] + lambda_period * (del / sqrt(del^2 + eps_l1^2))
        }
        g
      }

      opt <- try(
        stats::optim(x0, fn, gr, method = "L-BFGS-B", lower = lower,
                     control = list(factr = 1e-12, maxit = 1000L)),
        silent = TRUE
      )
      if (inherits(opt, "try-error")) return(NULL)
      u_hat <- as.numeric(A %*% opt$par)
    } else {
      u_hat <- try(as.numeric(solve(H_base, b)), silent = TRUE)
      if (inherits(u_hat, "try-error")) return(NULL)
    }

    slopes <- u_hat[1:m] * scale_y
    deltas <- if (n_py > 0L) u_hat[(m + 1L):(m + n_py)] * scale_y else numeric(0)

    grid_a <- seq(min(a_arr), max(a_arr), length.out = 200L)
    s_grid <- stats::approx(knots, slopes, xout = grid_a, rule = 2)$y
    # Exact trapezoidal integration of piecewise-linear slope -> smooth piecewise-quadratic level.
    eff <- c(0, cumsum(0.5 * (utils::head(s_grid, -1L) + utils::tail(s_grid, -1L)) * diff(grid_a)))

    dens <- vapply(grid_a, function(a) sum(abs(a_arr - a) < 1), numeric(1))
    sup <- dens >= max(min_density * n_obs, 10)
    if (!any(sup)) sup <- rep(TRUE, length(grid_a))
    pk <- which(sup)[which.max(eff[sup])]
    eff <- eff - eff[pk]
    # Identified means the peak sits INSIDE the supported range, not inside the
    # full grid. Comparing against the grid missed a curve still rising where the
    # data ran out, because the unsupported tail kept `pk` away from nrow(grid).
    sup_idx <- which(sup)
    ident <- length(sup_idx) > 2L && pk > min(sup_idx) && pk < max(sup_idx)
    if (!ident) {
      cli::cli_warn(
        c("Aging peak for {.val {f}} is not identified: it sits at the edge of the supported range.",
          i = "{.field peak_age} is a bound, not an estimate."))
    }

    curve_dt <- data.table::data.table(
      family = f, age = grid_a, effect = eff, supported = sup,
      peak_age = grid_a[pk], peak_identified = ident,
      plateau_lo = min(grid_a[eff > -0.005]),
      plateau_hi = max(grid_a[eff > -0.005]), n = n_obs
    )
    pe_dt <- if (n_py > 0L) {
      data.table::data.table(
        family = f, year = step_yrs,
        delta = deltas, cumulative = cumsum(deltas)
      )
    } else {
      NULL
    }
    list(curve = curve_dt, period = pe_dt)
  })

  fits <- Filter(Negate(is.null), fits)
  if (!length(fits)) return(.empty_aging())
  curves <- data.table::rbindlist(lapply(fits, `[[`, "curve"), fill = TRUE)
  if (!nrow(curves)) return(.empty_aging())
  pe_list <- Filter(Negate(is.null), lapply(fits, `[[`, "period"))
  period_effects <- if (length(pe_list)) {
    data.table::rbindlist(pe_list, fill = TRUE)
  } else {
    .empty_aging()$period_effects
  }

  peaks <- unique(curves[, .(family, peak_age, peak_identified,
                             plateau_lo, plateau_hi, n)])
  structure(
    list(curves = curves[], peaks = peaks[], period_effects = period_effects[]),
    class = "citius_aging"
  )
}
