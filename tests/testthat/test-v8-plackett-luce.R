test_that("detect_swimming_scm and convert_swimming_to_lcm catch untagged 25m SCM meets", {
  # Reproduces the exact Kyle Chalmers 45.16 (25m) vs 47.40 (50m) contamination bug
  dt <- data.table::data.table(
    person_id      = c(rep("chalmers", 6L), rep("pan", 4L), rep("popovici", 4L)),
    event_id       = "SW-100mFreestyle-M",
    competition_id = c("aus_trials_24", "fukuoka_23", "wc_25m_22", "untag_scm", "aus_ch_24", "nsw_24",
                       "doha_24", "chn_24", "untag_scm", "fukuoka_23",
                       "euros_24", "fukuoka_23", "untag_scm", "rome_24"),
    comp_name      = c("2024 AUS Olympic Trials", "World Aquatics Championships - Fukuoka 2023",
                       "16th FINA World Swimming Championships (25m) 2022", "Mystery Winter Gala",
                       "2024 AUS Championships (50m)", "2024 NSW State Open (50m)",
                       "World Aquatics Championships - Doha 2024", "2024 China Trials",
                       "Mystery Winter Gala", "World Aquatics Championships - Fukuoka 2023",
                       "European Championships (50m)", "World Aquatics Championships - Fukuoka 2023",
                       "Mystery Winter Gala", "Sette Colli (50m)"),
    course         = NA_character_,
    mark           = c(47.75, 47.15, 45.16, 45.40, 47.63, 48.00,
                       46.80, 46.97, 45.60, 47.43,
                       46.88, 47.50, 45.55, 47.30),
    course_offset  = 0.0306
  )
  dt[, perf := -log(mark)]

  out <- convert_swimming_to_lcm(dt, min_cmp = 3L)
  # Explicit name-matched (25m) swim is caught
  expect_true(out[competition_id == "wc_25m_22", is_scm])
  # Untagged WR-breaking / residual-flagged Mystery Winter Gala is caught
  expect_true(all(out[competition_id == "untag_scm", is_scm]))
  # Verified 50m Olympic Trials & World Champs stay LCM
  expect_false(any(out[competition_id %in% c("aus_trials_24", "fukuoka_23", "doha_24"), is_scm]))
  # Converted SCM perf is shifted down (slower) by course_offset
  expect_equal(
    out[competition_id == "wc_25m_22", perf_lcm],
    out[competition_id == "wc_25m_22", perf - 0.0306],
    tolerance = 1e-8
  )
  # Converted 45.16 SCM (~46.57 LCM equivalent) no longer looks 3.5% faster than WR
  expect_lt(out[competition_id == "wc_25m_22", perf_lcm], -log(46.4))
})

test_that("plackett_luce_probs exact analytical Top-3 matches Gumbel-Max and sums to 1 and 3", {
  scores <- c(2.4, 1.5, 1.1, 0.4, 0.0, -0.5, -1.2, -2.0)
  ids <- paste0("a", seq_along(scores))

  exact <- plackett_luce_probs(scores, athlete_id = ids, exact_max_k = 20L)
  expect_equal(sum(exact$p_gold), 1.0, tolerance = 1e-10)
  expect_equal(sum(exact$p_medal), 3.0, tolerance = 1e-8)
  expect_true(all(diff(exact$p_gold) < 0))
  expect_true(all(diff(exact$p_medal) < 0))
  expect_true(all(exact$p_medal >= exact$p_gold))

  # Compare against Gumbel-Max path (forced via exact_max_k = 2L)
  mc <- plackett_luce_probs(scores, athlete_id = ids, exact_max_k = 2L, n_sims_large = 60000L, seed = 123L)
  expect_equal(exact$p_gold, mc$p_gold, tolerance = 1e-10)
  expect_equal(exact$p_medal, mc$p_medal, tolerance = 0.008)
})

test_that("fit_plackett_luce and predict_plackett_luce recover true skill & support anchor_col1", {
  set.seed(2026)
  n_races <- 120L
  k_field <- 8L
  rows <- lapply(seq_len(n_races), function(r) {
    x1 <- rnorm(k_field)
    x2 <- rnorm(k_field)
    s_true <- 1.4 * x1 + 0.7 * x2
    gumbel <- -log(-log(runif(k_field, 1e-9, 1 - 1e-9)))
    pl <- rank(-(s_true + gumbel), ties.method = "first")
    data.table::data.table(race_id = paste0("r", r), athlete_id = paste0("a", seq_len(k_field)),
                           x1 = x1, x2 = x2, place = pl)
  })
  df <- data.table::rbindlist(rows)
  X <- as.matrix(df[, .(x1, x2)])

  mod <- fit_plackett_luce(X, df$race_id, df$place, l2 = 2.0)
  expect_s3_class(mod, "citius_pl_model")
  expect_equal(mod$convergence, 0L)
  expect_gt(mod$weights[["x1"]], mod$weights[["x2"]])
  expect_gt(mod$weights[["x2"]], 0.2)

  preds <- predict_plackett_luce(mod, X[1:16, ], df$race_id[1:16], df$athlete_id[1:16])
  expect_equal(nrow(preds), 16L)
  expect_equal(preds[, sum(p_gold), by = race_id]$V1, c(1.0, 1.0), tolerance = 1e-8)
  expect_equal(preds[, sum(p_medal), by = race_id]$V1, c(3.0, 3.0), tolerance = 1e-7)

  # anchor_col1 keeps col 1 unstandardized and near 1.0
  mod_s2 <- fit_plackett_luce(X, df$race_id, df$place, l2 = 20.0, anchor_col1 = TRUE)
  expect_equal(unname(mod_s2$mu[1L]), 0.0)
  expect_equal(unname(mod_s2$sd[1L]), 1.0)
  expect_gt(mod_s2$weights[["x1"]], 0.7)
})

test_that("compute_online_kalman_rating is strictly causal and tracks breakouts without heat drag", {
  hist <- data.table::data.table(
    athlete_id     = c(rep("breakout", 5L), rep("steady", 5L)),
    event_id       = "AT-200Metres-M",
    date           = as.Date(c("2025-05-01", "2025-07-01", "2026-04-01", "2026-06-15", "2026-08-01",
                               "2025-05-01", "2025-07-01", "2026-04-01", "2026-06-15", "2026-08-01")),
    perf_z         = c(0.0, 0.1, -1.2, 2.2, -3.0,   # slow coasted heat (-1.2), breakout final (+2.2), post-cutoff (-3.0)
                       0.5, 0.5,  0.5, 0.5,  3.5),  # post-cutoff (+3.5) must be ignored!
    round          = c("Final", "Final", "Round 1 - Heat", "Final", "Final",
                       "Final", "Final", "Final", "Final", "Final"),
    race_code      = "GW",
    competition_id = c("c1", "c2", "c3", "c4", "c_future",
                       "c1", "c2", "c3", "c4", "c_future")
  )

  k <- compute_online_kalman_rating(hist, as_of = as.Date("2026-07-27"), sport = "athletics")
  expect_equal(nrow(k), 2L)
  # Breakout athlete jumped well above steady athlete despite slow coasted heat, and ignored future c_future
  expect_gt(k[athlete_id == "breakout", kalman_mu], k[athlete_id == "steady", kalman_mu])
  expect_equal(k[athlete_id == "steady", kalman_mu], 0.5, tolerance = 1e-6)
  expect_equal(k[athlete_id == "breakout", n_obs], 4L)
})

test_that("compute_plackett_luce_elo orders consistent championship winners ahead of losers", {
  races <- data.table::rbindlist(lapply(1:6, function(i) {
    data.table::data.table(
      race_key       = paste0("rk_", i),
      event_id       = "AT-1500Metres-W",
      date           = as.Date("2025-05-01") + i * 20L,
      athlete_id     = c("champ", "silver", "bronze", "fourth"),
      place          = c(1L, 2L, 3L, 4L),
      race_code      = if (i == 6L) "OW" else "GW",
      round          = "Final",
      competition_id = paste0("comp_", i)
    )
  }))

  elo <- compute_plackett_luce_elo(races, as_of = as.Date("2025-10-01"))
  data.table::setkey(elo, athlete_id)
  expect_gt(elo["champ", pl_elo_fast], elo["silver", pl_elo_fast])
  expect_gt(elo["silver", pl_elo_fast], elo["bronze", pl_elo_fast])
  expect_gt(elo["bronze", pl_elo_fast], elo["fourth", pl_elo_fast])
  expect_gt(elo["champ", major_gold_w], 0.8)
  expect_equal(elo["fourth", major_medal_w], 0.0)

  # Strict causality: cutoff before race 6 excludes the OW major
  elo_pre <- compute_plackett_luce_elo(races, as_of = as.Date("2025-08-20"))
  expect_equal(elo_pre[athlete_id == "champ", major_gold_w], 0.0)
})

test_that("blend_v8_v7_probs preserves valid probability simplices", {
  d8 <- data.table::data.table(race_id = "r1", athlete_id = c("a", "b", "c", "d"),
                               p_gold = c(0.60, 0.25, 0.10, 0.05),
                               p_medal = c(0.95, 0.85, 0.70, 0.50))
  d7 <- data.table::data.table(race_id = "r1", athlete_id = c("a", "b", "c", "d"),
                               p_gold = c(0.45, 0.30, 0.15, 0.10),
                               p_medal = c(0.88, 0.82, 0.72, 0.58))
  bl <- blend_v8_v7_probs(d8, d7, w_v8 = 0.75)
  expect_equal(sum(bl$p_gold), 1.0, tolerance = 1e-10)
  expect_equal(sum(bl$p_medal), 3.0, tolerance = 1e-7)
})
