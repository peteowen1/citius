test_that("compute_pacing_split_features distinguishes negative-split finishers from faders", {
  # Swimmer A (200m = 4x50m): controlled negative split (27.0, 29.0, 28.2, 27.5)
  # Swimmer B (200m = 4x50m): fast start, heavy fade (25.5, 28.0, 29.5, 31.0)
  sp <- data.frame(
    race_id = rep("R200", 8),
    athlete_id = c(rep("A", 4), rep("B", 4)),
    lap_num = c(1:4, 1:4),
    lap_time_sec = c(27.0, 29.0, 28.2, 27.5, 25.5, 28.0, 29.5, 31.0),
    stringsAsFactors = FALSE
  )
  out <- compute_pacing_split_features(sp)
  a <- out[out$athlete_id == "A", ]
  b <- out[out$athlete_id == "B", ]

  expect_equal(a$n_laps, 4L)
  expect_equal(a$total_time_sec, 111.7, tolerance = 1e-9)
  expect_lt(a$negative_split_ratio, 0.0) # faster second 100m!
  expect_gt(b$negative_split_ratio, 0.05) # heavy fade
  expect_lt(a$closing_lap_ratio, 1.0) # kicked home on final 50m
  expect_gt(b$closing_lap_ratio, 1.0) # faded on final 50m
})
