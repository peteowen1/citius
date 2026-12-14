test_that("default_cross_event_pairs returns core and extended bidirectional pairs", {
  core <- default_cross_event_pairs(extended = FALSE)
  ext  <- default_cross_event_pairs(extended = TRUE)
  expect_true(all(c("src_event_id", "event_id", "group") %in% names(core)))
  expect_gt(nrow(ext), nrow(core))
  expect_true(all(c("100m<->200m", "400m<->800m", "1500m<->5000m",
                    "5k<->10k<->HM<->Mar", "Indoor<->Outdoor") %in% core$group))
  # Every edge has a reverse edge
  fwd <- paste(core$src_event_id, core$event_id, sep = "|")
  rev <- paste(core$event_id, core$src_event_id, sep = "|")
  expect_true(all(rev %in% fwd))
})

test_that("fit_cross_event_transfer recovers linear slope, intercept, and tau2", {
  set.seed(123)
  n_ath <- 120L
  ids <- sprintf("a%03d", seq_len(n_ath))
  z <- rnorm(n_ath, 0, 0.03)
  # 100m ability centred at -2.35, 200m at -3.05 with slope 1.15
  ab_100 <- data.table::data.table(
    athlete_id = ids, event_id = "AT-100Metres-M",
    ability = -2.35 + z, ability_raw = -2.35 + z + rnorm(n_ath, 0, 0.002),
    sigma = 0.015, sigma_between = 0.03, w_total = 8, shrinkage = 0.05,
    prior_mu = -2.35, ability_se = 0.005
  )
  ab_200 <- data.table::data.table(
    athlete_id = ids, event_id = "AT-200Metres-M",
    ability = -3.05 + 1.15 * z + rnorm(n_ath, 0, 0.005),
    ability_raw = -3.05 + 1.15 * z + rnorm(n_ath, 0, 0.005),
    sigma = 0.016, sigma_between = 0.035, w_total = 6, shrinkage = 0.06,
    prior_mu = -3.05, ability_se = 0.006
  )
  ab <- data.table::rbindlist(list(ab_100, ab_200))
  tf <- fit_cross_event_transfer(ab, pairs = default_cross_event_pairs(extended = FALSE),
                                 min_athletes = 30L)
  row_12 <- tf[src_event_id == "AT-100Metres-M" & event_id == "AT-200Metres-M"]
  expect_equal(nrow(row_12), 1L)
  expect_gt(row_12$r, 0.90)
  expect_equal(row_12$beta, 1.15, tolerance = 0.12)
  expect_gt(row_12$tau2, 0)
})

test_that("apply_cross_event_prior helps debutants and thin records without distorting deep records", {
  tf <- data.table::data.table(
    src_event_id = "AT-100Metres-M",
    event_id     = "AT-200Metres-M",
    group        = "100m<->200m",
    n_athletes   = 500L,
    alpha        = -0.70,
    beta         = 1.00,
    r            = 0.80,
    r2           = 0.64,
    tau2         = 0.0002,
    prior_mu     = -3.10,
    sigma_between = 0.03,
    sigma_within  = 0.02
  )
  # Elite sprinter: fast 100m (-2.28 -> implies 200m -2.98 vs club prior -3.10)
  #   - "deb": debutant in 200m (no 200m row)
  #   - "thin": 1 slow 200m mark (-3.05, w_total = 0.5)
  #   - "deep": 40 strong 200m marks (-2.96, w_total = 40)
  ab <- data.table::data.table(
    athlete_id    = c("deb", "thin", "deep", "thin", "deep"),
    event_id      = c("AT-100Metres-M", "AT-100Metres-M", "AT-100Metres-M",
                      "AT-200Metres-M", "AT-200Metres-M"),
    ability       = c(-2.28, -2.28, -2.28, -3.073, -2.961),
    ability_raw   = c(-2.28, -2.28, -2.28, -3.050, -2.960),
    sigma         = c(0.015, 0.015, 0.015, 0.020, 0.020),
    ability_se    = c(0.004, 0.004, 0.004, 0.020, 0.003),
    n             = c(10L, 10L, 10L, 1L, 40L),
    n_eff         = c(8, 8, 8, 1, 30),
    w_total       = c(10, 10, 10, 0.5, 40),
    shrinkage     = c(0.04, 0.04, 0.04, 0.47, 0.011),
    prior_mu      = c(-2.40, -2.40, -2.40, -3.10, -3.10),
    sigma_between = c(0.03, 0.03, 0.03, 0.03, 0.03)
  )

  res <- apply_cross_event_prior(ab, tf, gamma = 0.75, source_damp = 0.5,
                                 include_debutants = TRUE)
  # Debutant receives a 200m prior row far above the club mean -3.10
  deb_200 <- res[athlete_id == "deb" & event_id == "AT-200Metres-M"]
  expect_equal(nrow(deb_200), 1L)
  expect_equal(deb_200$n, 0L)
  expect_equal(deb_200$transfer_n_sources, 1L)
  expect_gt(deb_200$ability, -3.02)
  expect_lt(deb_200$ability, -2.98)

  # Thin 200m athlete moves up substantially toward -2.98
  thin_200 <- res[athlete_id == "thin" & event_id == "AT-200Metres-M"]
  expect_gt(thin_200$ability, -3.04)

  # Deep 200m athlete barely moves (< 0.002)
  deep_200 <- res[athlete_id == "deep" & event_id == "AT-200Metres-M"]
  expect_lt(abs(deep_200$ability - (-2.961)), 0.002)

  # gamma = 0 is a no-op on ability values
  res0 <- apply_cross_event_prior(ab, tf, gamma = 0)
  expect_equal(res0$ability, ab$ability)
})
