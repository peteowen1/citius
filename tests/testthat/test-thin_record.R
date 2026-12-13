test_that("own-record prior keeps the shrinkage weight and swaps the target", {
  ab <- data.table::data.table(athlete_id = c("1", "2", "3"), event_id = "E",
    ability_raw = c(-5.47, -5.50, -5.60), shrinkage = c(0.27, 0.05, 0.5),
    prior_mu = -5.63)
  ab[, ability := (1 - shrinkage) * ability_raw + shrinkage * prior_mu]
  lg <- data.table::data.table(athlete_id = c("1", "2"), event_id = "E",
                               ability_raw = c(-5.44, -5.49))
  out <- suppressMessages(apply_own_record_prior(ab, lg))
  expect_equal(out$ability[1], (1 - 0.27) * -5.47 + 0.27 * -5.44)
  expect_equal(out$ability[2], (1 - 0.05) * -5.50 + 0.05 * -5.49)
  # no long-horizon row: unchanged, and said so
  expect_equal(out$ability[3], ab$ability[3])
  expect_false(out$own_prior_applied[3])
  expect_equal(out$ability_event_prior, ab$ability)
  # input not modified by reference
  expect_false("own_prior" %in% names(ab))
})

test_that("min_shrinkage limits the swap to large pulls", {
  ab <- data.table::data.table(athlete_id = c("1", "2"), event_id = "E",
    ability_raw = c(-5.47, -5.50), shrinkage = c(0.27, 0.05), prior_mu = -5.63)
  ab[, ability := (1 - shrinkage) * ability_raw + shrinkage * prior_mu]
  lg <- data.table::data.table(athlete_id = c("1", "2"), event_id = "E", ability_raw = c(-5.44, -5.49))
  out <- suppressMessages(apply_own_record_prior(ab, lg, min_shrinkage = 0.2))
  expect_equal(out$own_prior_applied, c(TRUE, FALSE))
  expect_equal(out$ability[2], ab$ability[2])
})

test_that("gap offsets are relative to recent racers and applied by bucket", {
  scored <- data.table::data.table(
    perf = c(-5.01, -5.01, -5.02, -5.03), ability = -5.00,
    gap_days = c(10, 30, 90, 400))
  off <- fit_gap_offsets(scored, min_n = 1)
  expect_equal(off[gap == "<60d", offset], 0)
  expect_equal(off[gap == "60-120d", offset], -0.01, tolerance = 1e-12)
  expect_equal(off[gap == ">365d", offset], -0.02, tolerance = 1e-12)
  ab <- data.table::data.table(ability = c(-5, -5, -5),
    last_date = as.Date(c("2025-12-20", "2025-10-01", "2024-01-01")))
  out <- suppressMessages(apply_gap_offsets(ab, as.Date("2026-01-01"), off))
  expect_equal(out$gap, c("<60d", "60-120d", ">365d"))
  expect_equal(out$ability, c(-5, -5.01, -5.02), tolerance = 1e-12)
  # a bucket with no offset row gets 0, not NA
  out2 <- suppressMessages(apply_gap_offsets(ab, as.Date("2026-01-01"), off[gap != ">365d"]))
  expect_equal(out2$ability[3], -5)
})

test_that("thin-record helpers refuse malformed input", {
  expect_error(apply_own_record_prior(data.table::data.table(x = 1), data.table::data.table()), "lacks")
  expect_error(fit_gap_offsets(data.table::data.table(perf = 1, ability = 1, gap_days = 100)), "anchor")
  expect_error(apply_gap_offsets(data.table::data.table(ability = 1, last_date = Sys.Date()),
                                 Sys.Date(), data.table::data.table(gap = "nope", offset = 0)), "Unknown")
})

test_that("apply_record_blend computes a*R + (1-a)*L and zeroes shrinkage where applied", {
  ab <- data.table::data.table(athlete_id = c("1", "2", "3"), event_id = "E",
                               ability = c(-5.6, -5.5, -5.4), shrinkage = c(0.9, 0.1, 0.5))
  rec <- data.table::data.table(athlete_id = c("1", "2"), event_id = "E", ability_raw = c(-5.45, -5.50),
                                w_total = c(0.2, 2.0), shrinkage = c(0.5, 0.05))
  lng <- data.table::data.table(athlete_id = c("1", "2"), event_id = "E", ability_raw = c(-5.47, -5.52))
  out <- suppressMessages(apply_record_blend(ab, rec, lng, kappa_mult = 0.5))
  kR1 <- 0.5 * 0.2 / 0.5; a1 <- 0.2 / (0.2 + 0.5 * kR1)
  expect_equal(out$ability[1], a1 * -5.45 + (1 - a1) * -5.47)
  expect_equal(out$blend_a[1], a1)
  expect_equal(out$blend_wR[1:2], c(0.2, 2.0)); expect_true(is.na(out$blend_wR[3]))
  expect_equal(out$shrinkage[1:2], c(0, 0))
  # athlete 3 has no refit rows: untouched, flagged
  expect_false(out$blend_applied[3]); expect_equal(out$ability[3], -5.4); expect_equal(out$shrinkage[3], 0.5)
  expect_equal(out$athlete_id, ab$athlete_id)            # same rows, same order
  expect_equal(ab$ability, c(-5.6, -5.5, -5.4))          # input not modified
})

test_that("apply_record_blend falls back on non-finite inputs and validates arguments", {
  ab <- data.table::data.table(athlete_id = "1", event_id = "E", ability = -5.6, shrinkage = 0.9)
  rec <- data.table::data.table(athlete_id = "1", event_id = "E", ability_raw = -5.45, w_total = 0, shrinkage = 1)
  lng <- data.table::data.table(athlete_id = "1", event_id = "E", ability_raw = -5.47)
  out <- suppressMessages(apply_record_blend(ab, rec, lng))
  expect_false(out$blend_applied); expect_equal(out$ability, -5.6); expect_equal(out$shrinkage, 0.9)
  expect_error(apply_record_blend(ab, rec, lng, kappa_mult = 0), "positive")
  expect_error(apply_record_blend(ab[, !"shrinkage"], rec, lng), "lacks")
})

test_that("apply_record_blend keeps integer athlete ids integer", {
  ab <- data.table::data.table(athlete_id = 1:2, event_id = "E", ability = c(-5.6, -5.5), shrinkage = c(0.5, 0.5))
  rec <- data.table::data.table(athlete_id = c("1", "2"), event_id = "E", ability_raw = c(-5.5, -5.5),
                                w_total = c(1, 1), shrinkage = c(0.2, 0.2))
  lng <- data.table::data.table(athlete_id = c("1", "2"), event_id = "E", ability_raw = c(-5.5, -5.5))
  out <- suppressMessages(apply_record_blend(ab, rec, lng))
  expect_type(out$athlete_id, "integer"); expect_true(all(out$blend_applied))
})

test_that("estimate_ability opt-in round weighting is inert by default and acts when used", {
  set.seed(1)
  res <- data.table::data.table(
    athlete_id = rep(c("a", "b", "c"), each = 6), event_id = "AT-800Metres-W",
    date = rep(as.Date("2026-01-01") + seq(0, 150, 30), 3),
    round = rep(c("Final", "Semifinal - Heat", "Round 1 - Heat"), 6),
    perf = -log(c(115, 119, 121, 114, 118, 120, 116, 116.5, 117, 115.5, 116, 117.5, 118, 118.5, 119, 117.5, 118, 119)))
  base <- suppressWarnings(suppressMessages(estimate_ability(res, as_of = as.Date("2026-07-01"), half_life = 180, adjust_context = FALSE)))
  res[, w1 := 1]
  same <- suppressWarnings(suppressMessages(estimate_ability(res, as_of = as.Date("2026-07-01"), half_life = 180, adjust_context = FALSE, weight_col = "w1")))
  expect_equal(same$ability_raw, base$ability_raw)
  res[, w0 := data.table::fifelse(round == "Final", 1, 0)]
  fin <- suppressWarnings(suppressMessages(estimate_ability(res, as_of = as.Date("2026-07-01"), half_life = 180, adjust_context = FALSE,
                                                            weight_col = "w0", return_rows = TRUE)))
  rows <- attr(fin, "rows")
  expect_true(is.data.frame(rows)); expect_true(all(rows$round == "Final")); expect_true("w" %in% names(rows))
  expect_gt(fin[athlete_id == "a", ability_raw], base[athlete_id == "a", ability_raw])  # a's slow heats no longer count
  expect_null(attr(base, "rows"))
  res[, wneg := -1]
  expect_error(estimate_ability(res, as_of = as.Date("2026-07-01"), weight_col = "wneg", adjust_context = FALSE), ">= 0")
})

test_that("apply_record_blend shrinks inactive long component L toward prior_mu via w_total_long", {
  prior_mu <- -5.70
  # Athlete 1: active (high w_R and w_L); Athlete 2: 1.5yr inactive (tiny w_R, moderate w_L);
  # Athlete 3: multi-year inactive (tiny w_R and tiny w_L -> must regress strongly toward prior_mu).
  ab <- data.table::data.table(
    athlete_id = c("active", "lapsed", "retired"),
    event_id = "AT-1500Metres-M",
    ability = c(-5.35, -5.45, -5.65),
    shrinkage = c(0.05, 0.50, 0.95),
    prior_mu = prior_mu
  )
  # Common kappa = 0.25 across all three
  k_val <- 0.25
  wR <- c(4.0, 0.05, 0.001)
  wL <- c(8.0, 0.60, 0.02)
  rec <- data.table::data.table(
    athlete_id = ab$athlete_id, event_id = ab$event_id,
    ability_raw = c(-5.35, -5.35, -5.35),
    w_total = wR, shrinkage = k_val / (wR + k_val)
  )
  lng <- data.table::data.table(
    athlete_id = ab$athlete_id, event_id = ab$event_id,
    ability_raw = c(-5.35, -5.35, -5.35),
    w_total = wL, shrinkage = k_val / (wL + k_val),
    prior_mu = prior_mu
  )
  out <- suppressMessages(apply_record_blend(ab, rec, lng, kappa_mult = 0.5))
  expect_true(all(out$blend_applied))
  # Active athlete stays virtually unshrunk near -5.35
  expect_gt(out$ability[1], -5.355)
  expect_lt(out$shrinkage[1], 0.01)
  # Lapsed athlete regresses meaningfully toward prior_mu; retired athlete regresses strongly
  expect_lt(out$ability[2], out$ability[1])
  expect_lt(out$ability[3], out$ability[2])
  expect_lt(abs(out$ability[3] - prior_mu), 0.05)
  expect_gt(out$shrinkage[3], 0.90)
  # Exact formula check on lapsed athlete
  a2 <- wR[2] / (wR[2] + 0.5 * k_val)
  relL2 <- wL[2] / (wL[2] + k_val)
  L2_shrunk <- relL2 * (-5.35) + (1 - relL2) * prior_mu
  expect_equal(out$ability[2], a2 * (-5.35) + (1 - a2) * L2_shrunk, tolerance = 1e-12)
  expect_equal(out$shrinkage[2], (1 - a2) * (1 - relL2), tolerance = 1e-12)
})
