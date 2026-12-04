test_that("apply_peaking_velocity is strictly causal and EB-shrunk", {
  ab <- data.table::data.table(
    athlete_id = c("a1", "a2", "a3"),
    event_id = rep("AT-100Metres-M", 3),
    ability = c(0.10, 0.10, 0.10),
    ability_peak = c(0.11, 0.11, 0.11)
  )
  as_of <- as.Date("2026-08-01")
  hist <- data.table::data.table(
    athlete_id = c(
      # a1: peaking (+0.02 in last 45d across 3 races vs 0.10 earlier)
      rep("a1", 3), rep("a1", 3),
      # a1 future mark on as_of (MUST BE IGNORED!)
      "a1",
      # a2: fading (-0.02 in last 45d across 1 race)
      "a2", "a2",
      # a3: only old marks (no recent races -> 0 delta)
      "a3"
    ),
    event_id = rep("AT-100Metres-M", 10),
    date = as.Date(c(
      "2026-07-01", "2026-07-10", "2026-07-20",
      "2026-02-01", "2026-03-01", "2026-04-01",
      "2026-08-01",
      "2026-07-15", "2026-03-01",
      "2026-03-01"
    )),
    perf = c(0.12, 0.12, 0.12, 0.10, 0.10, 0.10, 0.99, 0.08, 0.10, 0.10)
  )

  out <- apply_peaking_velocity(ab, hist, as_of = as_of, window_days = 45L,
                                lookback_days = 365L, pseudo_n = 3.0, beta = 0.50)

  # a1: (0.12 - 0.10) * (3 / 6) = +0.01 -> ability shift = +0.005 (future 0.99 ignored!)
  expect_equal(out[athlete_id == "a1", peaking_delta], 0.01, tolerance = 1e-10)
  expect_equal(out[athlete_id == "a1", ability], 0.105, tolerance = 1e-10)
  expect_equal(out[athlete_id == "a1", ability_peak], 0.115, tolerance = 1e-10)

  # a2: (0.08 - 0.10) * (1 / 4) = -0.005 -> ability shift = -0.0025
  expect_equal(out[athlete_id == "a2", peaking_delta], -0.005, tolerance = 1e-10)
  expect_equal(out[athlete_id == "a2", ability], 0.0975, tolerance = 1e-10)

  # a3: no recent marks -> 0 shift
  expect_equal(out[athlete_id == "a3", peaking_delta], 0.0)
  expect_equal(out[athlete_id == "a3", ability], 0.10)
})

test_that("apply_v7_calibration_defaults sets form_sd and idempotently scales swimming sigma", {
  cal <- list(
    events = data.table::data.table(event_id = "SW-100Free-M", sigma_within = 0.020),
    form_sd = NULL
  )
  cal_at <- apply_v7_calibration_defaults(cal, sport = "athletics")
  expect_equal(cal_at$form_sd, 0.004)
  expect_equal(cal_at$events$sigma_within, 0.020)

  cal_sw <- apply_v7_calibration_defaults(cal, sport = "swimming", swim_sigma_scale = 0.60)
  expect_equal(cal_sw$form_sd, 0.004)
  expect_equal(cal_sw$events$sigma_within, 0.012, tolerance = 1e-12)
  # Input not mutated and second call is idempotent
  expect_equal(cal$events$sigma_within, 0.020)
  cal_sw2 <- apply_v7_calibration_defaults(cal_sw, sport = "swimming", swim_sigma_scale = 0.60)
  expect_equal(cal_sw2$events$sigma_within, 0.012, tolerance = 1e-12)
})
