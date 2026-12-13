skip_if_not_installed("mgcv")

# Athletes observed at many ages, with a planted quadratic age curve peaking at
# a known age. Ability varies across athletes so the curve must be recovered
# from within-athlete variation, not from comparing athletes to each other.
synthetic_careers <- function(n_athletes = 120, peak = 26, curvature = 0.0004,
                              event_id = "AT-100Metres-M", sigma = 0.004,
                              age_lo = 19, age_hi = 34, seed = 12) {
  set.seed(seed)
  ability <- stats::rnorm(n_athletes, to_perf(10, -1L), 0.03)
  data.table::rbindlist(lapply(seq_len(n_athletes), function(i) {
    ages <- seq(age_lo, age_hi, by = 0.5)
    data.table::data.table(
      athlete_id = as.character(i), event_id = event_id,
      date = Sys.Date() - seq_along(ages), age = ages,
      round = "F", race_code = "OW",
      perf = ability[i] - curvature * (ages - peak)^2 +
        stats::rnorm(length(ages), 0, sigma))
  }))
}

test_that("the planted peak age is recovered", {
  ag <- fit_aging_curve(synthetic_careers(peak = 26))
  expect_s3_class(ag, "citius_aging")
  sprint <- ag$peaks[family == "sprint"]
  expect_true(sprint$peak_identified)
  expect_lt(abs(sprint$peak_age - 26), 1.5)
})

test_that("a different planted peak moves the estimate", {
  young <- fit_aging_curve(synthetic_careers(peak = 22, age_lo = 17, age_hi = 32))
  old <- fit_aging_curve(synthetic_careers(peak = 31, age_lo = 22, age_hi = 38))
  expect_lt(young$peaks[family == "sprint"]$peak_age,
            old$peaks[family == "sprint"]$peak_age)
})

test_that("ability differences between athletes do not leak into the curve", {
  # Athletes are given a strong ability spread but an identical age curve. A
  # cross-sectional fit would be contaminated; a within-athlete one is not.
  wide <- synthetic_careers(peak = 26)
  ag <- fit_aging_curve(wide)
  expect_lt(abs(ag$peaks[family == "sprint"]$peak_age - 26), 1.5)
})

test_that("a peak at the edge of support is flagged, not reported as fact", {
  # Observation stops at 28 while the true peak is 34: the curve is still
  # rising where the data ends, so the peak is not identified.
  suppressWarnings({
    ag <- fit_aging_curve(synthetic_careers(peak = 34, age_lo = 18, age_hi = 28))
  })
  expect_false(ag$peaks[family == "sprint"]$peak_identified)
})

test_that("fitting warns when a peak is unidentified", {
  expect_warning(
    fit_aging_curve(synthetic_careers(peak = 34, age_lo = 18, age_hi = 28)),
    "not identified"
  )
})

test_that("sparse tails cannot set the peak", {
  # A handful of results at age 40 must not outvote thousands in the twenties.
  main <- synthetic_careers(peak = 26, age_lo = 20, age_hi = 30)
  tail_rows <- data.table::data.table(
    athlete_id = rep(c("t1", "t2"), each = 3), event_id = "AT-100Metres-M",
    date = Sys.Date() - 1:6, age = rep(c(39, 40, 41), 2),
    round = "F", race_code = "OW",
    perf = to_perf(10, -1L) + c(0, 0.05, 0.10, 0, 0.05, 0.10))
  ag <- suppressWarnings(fit_aging_curve(rbind(main, tail_rows)))
  expect_lt(ag$peaks[family == "sprint"]$peak_age, 32)
})

test_that("age_adjustment is zero at peak and negative away from it", {
  ag <- fit_aging_curve(synthetic_careers(peak = 26))
  peak <- ag$peaks[family == "sprint"]$peak_age
  expect_equal(age_adjustment(peak, "AT-100Metres-M", ag), 0, tolerance = 1e-6)
  expect_lt(age_adjustment(peak - 6, "AT-100Metres-M", ag), 0)
  expect_lt(age_adjustment(peak + 6, "AT-100Metres-M", ag), 0)
})

test_that("age_adjustment degrades to no correction without a curve", {
  expect_equal(age_adjustment(c(22, 30), "AT-100Metres-M", NULL), c(0, 0))
  expect_equal(age_adjustment(25, "SW-100mFreestyle-M", .empty_aging()), 0)
})

test_that("project_ability shifts a young athlete toward peak", {
  ag <- fit_aging_curve(synthetic_careers(peak = 26))
  ab <- data.table::data.table(
    athlete_id = "x", event_id = "AT-100Metres-M",
    ability = to_perf(10, -1L), sigma = 0.01,
    age_ref = 20, age_now = 26)
  out <- project_ability(ab, ag)
  expect_gt(out$ability, ab$ability)   # improving toward peak
  expect_gt(out$age_shift, 0)
})

test_that("project_ability requires the age columns", {
  ag <- fit_aging_curve(synthetic_careers())
  bad <- data.table::data.table(athlete_id = "x", event_id = "AT-100Metres-M",
                                ability = 1, sigma = 0.01)
  expect_error(project_ability(bad, ag), "missing required")
})

test_that("empty input returns an empty curve object", {
  ag <- fit_aging_curve(synthetic_careers()[0])
  expect_s3_class(ag, "citius_aging")
  expect_equal(nrow(ag$peaks), 0)
})

test_that("estimate_ability reports the weighted mean age, not the career mean", {
  # An athlete with a long junior record plus recent senior form: recency
  # weighting means the estimate reflects the recent races, so age_ref must sit
  # near the recent ages, not the midpoint of the whole career.
  today <- as.Date("2026-07-30")
  h <- data.table::data.table(
    athlete_id = "x", event_id = "AT-100Metres-M",
    date = c(today - (8:5) * 365, today - (60:1) * 7),
    race_code = "OW", round = "F"
  )
  h[, age := 18 + as.numeric(date - min(date)) / 365.25]
  h[, perf := to_perf(10, -1L)]

  ab <- estimate_ability(h, as_of = today, adjust_context = FALSE, half_life = 365)
  expect_true("age_ref" %in% names(ab))
  expect_gt(ab$age_ref, mean(h$age))       # weighted toward recent, older ages
  expect_lt(abs(ab$age_ref - max(h$age)), 2)
})

test_that("project_ability warns on an implausibly large shift", {
  # Steep curve spanning the junior years, so a career-mean age_ref produces a
  # shift big enough to trip the guard — which is exactly the real failure:
  # a junior-heavy career mean projected all the way to peak.
  ag <- fit_aging_curve(synthetic_careers(peak = 26, curvature = 0.0012,
                                          age_lo = 16, age_hi = 32))
  bad <- data.table::data.table(
    athlete_id = "x", event_id = "AT-100Metres-M",
    ability = to_perf(10, -1L), sigma = 0.01,
    age_ref = 16, age_now = 26)          # career-mean-age mistake
  rlang::reset_warning_verbosity("citius_big_age_shift")
  expect_warning(project_ability(bad, ag), "age_ref")
})

test_that("a correctly-referenced projection produces a small shift", {
  ag <- fit_aging_curve(synthetic_careers(peak = 26))
  ok <- data.table::data.table(
    athlete_id = "x", event_id = "AT-100Metres-M",
    ability = to_perf(10, -1L), sigma = 0.01,
    age_ref = 24.5, age_now = 26)
  out <- project_ability(ok, ag)
  expect_lt(abs(out$age_shift), 0.02)
})

test_that("fit_aging_curve tolerates data that already has a family column", {
  # Reusing enriched data used to produce "cannot coerce type 'closure'": the
  # merge made family.x/family.y and the NSE fell through to stats::family.
  d <- synthetic_careers(peak = 26)
  d[, family := "sprint"]
  ag <- fit_aging_curve(d)
  expect_s3_class(ag, "citius_aging")
  expect_lt(abs(ag$peaks[family == "sprint"]$peak_age - 26), 1.5)
})

test_that("first differences recover an aging curve that centring flattens", {
  # Centring within athlete-event is fixed effects on an UNBALANCED panel: the
  # deviation at a given age depends on how much of the career was observed, so
  # the tails -- where the span mix is most skewed -- get flattened. Plant a
  # known curve on a deliberately unbalanced panel and check both estimators.
  set.seed(11)
  true_eff <- function(a) -0.004 * (a - 26)^2 / 4
  rows <- data.table::rbindlist(lapply(1:900, function(i) {
    start <- sample(16:32, 1); span <- sample(2:12, 1)
    ages <- start:min(start + span, 38)
    data.table::data.table(
      athlete_id = as.character(i), event_id = "AT-100Metres-M",
      age = ages, date = as.Date("2000-01-01") + (ages - 16) * 365,
      perf = to_perf(10.2, -1L) + stats::rnorm(1, 0, 0.02) + true_eff(ages) +
        stats::rnorm(length(ages), 0, 0.008))
  }))
  truth16 <- true_eff(16) - true_eff(26)

  at <- function(f, a) {
    cv <- data.table::as.data.table(f$curves)
    cv[which.min(abs(age - a))]$effect
  }
  cen <- fit_aging_curve(rows, min_results = 50L, method = "centred")
  dif <- fit_aging_curve(rows, min_results = 50L, method = "difference")

  # Differencing must recover more of the planted tail than centring does.
  expect_gt(abs(at(dif, 16)), abs(at(cen, 16)))
  # And it must land near the true peak, which centring misses.
  expect_lt(abs(dif$peaks$peak_age[1] - 26), 1.5)
  # Sanity: it should not overshoot the planted effect wildly.
  expect_lt(abs(at(dif, 16)), abs(truth16) * 1.5)
})

test_that("age_adjustment extrapolates post-peak decline smoothly past upper age endpoint", {
  ag <- fit_aging_curve(synthetic_careers(peak = 26, curvature = 0.0004,
                                          age_lo = 19, age_hi = 40))
  a_max <- max(ag$curves[family == "sprint"]$age)
  e_max <- age_adjustment(a_max, "AT-100Metres-M", ag)
  e_45  <- age_adjustment(45, "AT-100Metres-M", ag)
  e_59  <- age_adjustment(59, "AT-100Metres-M", ag)
  # Smooth linear decline past upper endpoint — NOT flat-clamped at a_max / 45
  expect_lt(e_45, e_max)
  expect_lt(e_59, e_45)
  # Continuity at the upper boundary
  expect_equal(age_adjustment(a_max + 1e-6, "AT-100Metres-M", ag), e_max, tolerance = 1e-5)
  # Constant slope beyond a_max: (e_59 - e_45) / 14 == (e_45 - e_max) / (45 - a_max)
  expect_equal((e_59 - e_45) / 14, (e_45 - e_max) / (45 - a_max), tolerance = 1e-9)
})

test_that("period_fe controls for a synthetic super-shoe era shock and prevents false late peak", {
  # Multi-cohort road/marathon panel (2005-2025) with true peak at 31 and a
  # steep super-shoe step (+4.5% ramping over 2017-2020) while corpus volume
  # expands in recent years (mirroring World Athletics road running).
  set.seed(2026)
  n_ath <- 900L
  rows <- data.table::rbindlist(lapply(seq_len(n_ath), function(i) {
    # Heavy recent-era sampling like the real WA corpus (75% starting 2015+)
    y0 <- if (i <= 225L) sample(2005:2014, 1L) else sample(2015:2020, 1L)
    span <- sample(3:8, 1L)
    yrs <- y0:min(y0 + span, 2025L)
    age0 <- stats::runif(1, 22, 39)
    ages <- age0 + (yrs - y0)
    ab <- stats::rnorm(1, to_perf(7800, -1L), 0.05)
    shoe <- pmin(pmax(yrs - 2016, 0), 4) * 0.01125
    age_eff <- -0.00025 * (ages - 31)^2
    data.table::data.table(
      athlete_id = as.character(i),
      event_id = "AT-Marathon-M",
      date = as.Date(paste0(yrs, "-04-15")),
      age = ages,
      perf = ab + age_eff + shoe + stats::rnorm(length(yrs), 0, 0.012)
    )
  }))

  ag_no_fe <- suppressWarnings(
    fit_aging_curve(rows, method = "difference", period_fe = FALSE)
  )
  ag_fe <- fit_aging_curve(rows, method = "difference", period_fe = TRUE)

  pk_no_fe <- ag_no_fe$peaks[family == "road"]
  pk_fe <- ag_fe$peaks[family == "road"]

  # Without period control, the super-shoe era shock pushes the apparent peak
  # far past the true physiological peak of 31.
  expect_gt(pk_no_fe$peak_age, pk_fe$peak_age + 3)

  # With period_fe = TRUE, the physiological peak is cleanly identified near 31
  # (never pushed to 46+), period_effects recovers the positive 2017-2020 jump,
  # and the fitted curve is strictly concave (non-increasing first differences).
  expect_true(pk_fe$peak_identified)
  expect_lt(abs(pk_fe$peak_age - 31), 2.5)
  expect_lt(pk_fe$peak_age, 38)

  pe <- ag_fe$period_effects[family == "road" & year >= 2017L & year <= 2020L]
  expect_gt(sum(pe$delta), 0.02)

  cv <- ag_fe$curves[family == "road"][order(age)]
  slopes <- diff(cv$effect) / diff(cv$age)
  expect_true(all(diff(slopes) <= 1e-8))
})

test_that("project_ability(method = 'hybrid_ou_age') applies exact M6_Hybrid_OU_Age dynamics", {
  ag <- fit_aging_curve(synthetic_careers(peak = 26, curvature = 0.0004,
                                          age_lo = 18, age_hi = 42))
  as_of <- as.Date("2026-11-15")

  ab <- data.table::data.table(
    athlete_id = c("young_active", "peak_active", "vet_40", "long_layoff", "no_age_layoff"),
    event_id = rep("AT-100Metres-M", 5L),
    ability = c(-2.32, -2.28, -2.30, -2.28, -2.28),
    sigma = rep(0.012, 5L),
    sigma_between = rep(0.05, 5L),
    prior_mu = rep(-2.45, 5L),
    shrinkage = c(0.05, 0.05, 0.05, 0.05, 0.05),
    age_ref = c(20.0, 25.8, 38.0, 26.0, NA_real_),
    age_now = c(22.0, 26.0, 41.0, 28.0, NA_real_),
    last_date = as_of - c(20L, 45L, 120L, 730L, 730L),
    page_sd = c(0.015, 0.014, 0.020, 0.035, 0.035)
  )

  out <- suppressWarnings(project_ability(ab, ag, method = "hybrid_ou_age", as_of = as_of))

  expect_true(all(c("age_shift", "ou_shift", "ability", "page_sd") %in% names(out)))
  expect_false(anyNA(out$ability))
  expect_false(anyNA(out$age_shift))
  expect_false(anyNA(out$ou_shift))
  expect_false(anyNA(out$page_sd))

  # 1. Young improving active athlete: positive age_shift, tiny OU shift -> net gain
  expect_gt(out[athlete_id == "young_active", age_shift], 0)
  expect_gt(out[athlete_id == "young_active", ability],
            ab[athlete_id == "young_active", ability])

  # 2. Peak-age active athlete: both shifts stay small
  expect_lt(abs(out[athlete_id == "peak_active", age_shift]), 0.005)
  expect_lt(abs(out[athlete_id == "peak_active", ou_shift]), 0.002)

  # 3. 40+ veteran: negative age_shift AND negative OU shift -> clear decline
  expect_lt(out[athlete_id == "vet_40", age_shift], 0)
  expect_lt(out[athlete_id == "vet_40", ou_shift], 0)
  expect_lt(out[athlete_id == "vet_40", ability], ab[athlete_id == "vet_40", ability])

  # 4. Long layoff (730d) reverts materially more via OU than peak_active (45d)
  expect_lt(out[athlete_id == "long_layoff", ou_shift],
            out[athlete_id == "peak_active", ou_shift])

  # 5. Missing age_now/age_ref gets age_shift == 0 (never fabricated) while still
  #    receiving exact OU reversion over the 730d layoff
  expect_equal(out[athlete_id == "no_age_layoff", age_shift], 0)
  dt_yr <- 730 / 365.25
  kp <- exp(-max(0, dt_yr - 0.0057) / 40.4694)
  mu_repl <- -2.45 + (-0.3118) * 0.05
  expected_ou <- (mu_repl - (-2.28)) * (1 - kp)
  expect_equal(out[athlete_id == "no_age_layoff", ou_shift], expected_ou, tolerance = 1e-12)
  expect_equal(out[athlete_id == "no_age_layoff", ability], -2.28 + expected_ou, tolerance = 1e-12)

  # 6. Exact closed-form verification on vet_40 row
  dt_v <- 120 / 365.25
  kp_v <- exp(-max(0, dt_v - 0.0057) / 40.4694)
  ou_v <- (mu_repl - (-2.30)) * (1 - kp_v)
  age_v <- 0.7226 * (1 - 0.05) * (
    age_adjustment(41.0, "AT-100Metres-M", ag) -
      age_adjustment(38.0, "AT-100Metres-M", ag)
  )
  expect_equal(out[athlete_id == "vet_40", ability], -2.30 + ou_v + age_v, tolerance = 1e-12)
})
