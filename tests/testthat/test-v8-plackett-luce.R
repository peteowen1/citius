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

test_that("detect_swimming_scm respects explicit LCM, SCY, World Cup 50m, Icelandic ISL, and Butterfly offsets", {
  dt <- data.table::data.table(
    person_id      = c("a", "b", "c", "d", "e"),
    event_id       = c("SW-50mButterfly-W", "SW-100mFreestyle-M", "SW-100mFreestyle-M", "SW-100mFreestyle-M", "SW-50mButterfly-W"),
    competition_id = c("se_club", "wc_2023_lcm", "isl_50m", "ncaa_scy", "wa_25m_fly"),
    comp_name      = c(
      "Guildford City SC L3 Summer Open Meet",
      "World Aquatics Swimming World Cup Berlin 2023",
      "IM50 The ISL Championship 2024",
      "NCAA Division I Championships SCY",
      "World Aquatics Swimming World Cup (25m) 2024"
    ),
    course         = c("LCM", NA_character_, NA_character_, "SCY", "SCM"),
    mark           = c(26.10, 47.80, 49.50, 41.20, 24.50),
    course_offset  = c(0.0111, 0.0306, 0.0306, 0.0306, 0.0111)
  )
  dt[, perf := -log(mark)]
  out <- convert_swimming_to_lcm(dt, empirical = FALSE)

  # Swim England "SC" (= Swimming Club) with explicit LCM stays LCM
  expect_false(out[competition_id == "se_club", is_scm])
  # 50m World Cup and Icelandic ISL do NOT trigger SCM without (25m)/SCM tag
  expect_false(out[competition_id == "wc_2023_lcm", is_scm])
  expect_false(out[competition_id == "isl_50m", is_scm])
  # SCY tagged cleanly and NOT shifted by 25m SCM offset
  expect_false(out[competition_id == "ncaa_scy", is_scm])
  expect_equal(out[competition_id == "ncaa_scy", course_inferred], "SCY")
  expect_equal(out[competition_id == "ncaa_scy", perf_lcm], out[competition_id == "ncaa_scy", perf])
  # Butterfly 0.0111 offset is NOT clamped up to 0.018
  expect_true(out[competition_id == "wa_25m_fly", is_scm])
  expect_equal(
    out[competition_id == "wa_25m_fly", perf_lcm],
    out[competition_id == "wa_25m_fly", perf - 0.0111],
    tolerance = 1e-8
  )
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

test_that("compute_online_kalman_rating robust_down protects finals from DNF/partial-score collapses", {
  # Reproduces Lindon Victor's 2024 Decathlon DNF (2,616 partial pts -> z = -6.0)
  hist <- data.table::data.table(
    athlete_id     = "victor",
    event_id       = "AT-Decathlon-M",
    date           = as.Date(c("2022-07-24", "2023-08-26", "2024-05-19", "2024-06-22")),
    perf_z         = c(1.50, 1.75, 1.42, -6.00),
    round          = "Final",
    race_code      = c("OW", "OW", "GL", "B"),
    competition_id = c("c1", "c2", "c3", "c4")
  )

  k_rob <- compute_online_kalman_rating(hist, as_of = as.Date("2024-08-01"), sport = "athletics", robust_down = TRUE)
  k_old <- compute_online_kalman_rating(hist, as_of = as.Date("2024-08-01"), sport = "athletics", robust_down = FALSE)

  # Without robust_down, one DNF partial score smashes kalman_mu negative;
  # with robust_down = TRUE (default), elite ability stays intact (> +1.0)
  expect_lt(k_old$kalman_mu, 0.0)
  expect_gt(k_rob$kalman_mu, 1.2)
  expect_gte(k_rob$kalman_innov, -0.5)
})

test_that("compute_plackett_luce_elo applies cadence-aware infrequent_fast_hl to 5k/10k/combined", {
  mk_races <- function(ev) {
    data.table::data.table(
      race_key       = paste0("rk_", ev),
      event_id       = ev,
      date           = as.Date("2023-08-20"),
      athlete_id     = c("champ", "second", "third", "fourth"),
      place          = c(1L, 2L, 3L, 4L),
      race_code      = "OW",
      round          = "Final",
      competition_id = "ow23"
    )
  }
  races <- data.table::rbindlist(list(mk_races("AT-100Metres-M"), mk_races("AT-10000Metres-M")))
  elo <- compute_plackett_luce_elo(races, as_of = as.Date("2024-08-19"), fast_hl = 365, infrequent_fast_hl = 540)
  elo_unif <- compute_plackett_luce_elo(races, as_of = as.Date("2024-08-19"), fast_hl = 365, infrequent_fast_hl = NULL)

  # 10,000m decays more slowly (540d) than 100m (365d) over a 365-day championship gap
  expect_gt(
    elo[athlete_id == "champ" & event_id == "AT-10000Metres-M", pl_elo_fast],
    elo[athlete_id == "champ" & event_id == "AT-100Metres-M", pl_elo_fast]
  )
  # 100m is bit-identical to uniform decay
  expect_equal(
    elo[athlete_id == "champ" & event_id == "AT-100Metres-M", pl_elo_fast],
    elo_unif[athlete_id == "champ" & event_id == "AT-100Metres-M", pl_elo_fast],
    tolerance = 1e-12
  )
})

test_that("compute_adjacent_event_transfer carries cross-event champion pedigree to adjacent distances only", {
  elo <- data.table::data.table(
    athlete_id    = c("kipyegon", "chebet", "thrower"),
    event_id      = c("AT-1500Metres-W", "AT-5000Metres-W", "AT-ShotPut-W"),
    pl_elo_fast   = c(1.40, 1.10, 1.50),
    pl_elo_career = c(1.80, 1.20, 1.60),
    major_gold_w  = c(2.50, 1.00, 2.00),
    major_medal_w = c(3.00, 1.50, 2.50)
  )
  kal <- data.table::data.table(
    athlete_id      = c("kipyegon", "kipyegon", "thrower"),
    event_id        = c("AT-1500Metres-W", "AT-5000Metres-W", "AT-ShotPut-W"),
    kalman_mu       = c(2.20, 1.60, 2.10),
    days_since_last = c(20.0, 368.0, 15.0)
  )
  tgt <- data.table::data.table(
    athlete_id = c("kipyegon", "chebet", "thrower"),
    event_id   = c("AT-5000Metres-W", "AT-10000Metres-W", "AT-5000Metres-W")
  )

  tr <- compute_adjacent_event_transfer(elo, target = tgt, kalman = kal)
  data.table::setkey(tr, athlete_id)
  # 1500m -> 5000m (w = 0.80) and 5000m -> 10000m (w = 0.88) transfer cleanly
  expect_equal(tr["kipyegon", eff_pl_elo_fast], 1.40 * 0.80, tolerance = 1e-8)
  expect_equal(tr["kipyegon", eff_major_gold_w], 2.50 * 0.80, tolerance = 1e-8)
  expect_equal(tr["kipyegon", eff_kalman_mu], 2.20 - 0.15, tolerance = 1e-8)
  expect_equal(tr["chebet", eff_pl_elo_fast], 1.10 * 0.88, tolerance = 1e-8)
  # Non-adjacent ShotPut -> 5000m receives ZERO transfer
  expect_equal(tr["thrower", eff_pl_elo_fast], 0.0, tolerance = 1e-12)
  expect_equal(tr["thrower", eff_major_gold_w], 0.0, tolerance = 1e-12)
})

test_that("is_betfair_close_gated_event gates only multi-day Combined events", {
  evs <- c("AT-Decathlon-M", "AT-Heptathlon-W", "AT-Pentathlon-W",
           "AT-100Metres-M", "AT-5000Metres-W", "AT-LongJump-M", NA_character_)
  expect_equal(
    is_betfair_close_gated_event(evs),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
})

test_that("compute_online_kalman_rating tactical_censor protects slow tactical wins without shielding non-tactical drops", {
  # Reproduces Andreas Almgren's slow tactical 10,000m wins (28:49/28:56) vs non-tactical 100m slow run
  hist_tac <- data.table::data.table(
    athlete_id     = "almgren",
    event_id       = "AT-10000Metres-M",
    date           = as.Date(c("2025-05-01", "2025-07-01", "2026-07-24")),
    perf_z         = c(2.10, 2.20, 0.90),
    round          = "Final",
    race_code      = c("A", "GL", "B"),
    place          = c(1L, 2L, 1L),
    competition_id = c("c1", "c2", "c3")
  )
  k_on  <- compute_online_kalman_rating(hist_tac, as_of = as.Date("2026-08-10"), tactical_censor = TRUE)
  k_off <- compute_online_kalman_rating(hist_tac, as_of = as.Date("2026-08-10"), tactical_censor = FALSE)
  expect_gt(k_on$kalman_mu, k_off$kalman_mu + 0.30)
  expect_gte(k_on$kalman_innov, 0.0)

  # Non-tactical 100m: slow win still updates normally (identical with tactical_censor TRUE/FALSE)
  hist_spr <- data.table::copy(hist_tac)[, event_id := "AT-100Metres-M"]
  s_on  <- compute_online_kalman_rating(hist_spr, as_of = as.Date("2026-08-10"), tactical_censor = TRUE)
  s_off <- compute_online_kalman_rating(hist_spr, as_of = as.Date("2026-08-10"), tactical_censor = FALSE)
  expect_equal(s_on$kalman_mu, s_off$kalman_mu, tolerance = 1e-12)
})

test_that("compute_adjacent_event_transfer unblock_tactical_kalman lifts recent slow-win tactical events only", {
  elo <- data.table::data.table(
    athlete_id = c("almgren", "sprinter"), event_id = c("AT-5000Metres-M", "AT-200Metres-M"),
    pl_elo_fast = c(0.8, 0.8), pl_elo_career = c(0.8, 0.8), major_gold_w = c(0, 0), major_medal_w = c(0, 0)
  )
  kal <- data.table::data.table(
    athlete_id      = c("almgren", "almgren", "sprinter", "sprinter"),
    event_id        = c("AT-5000Metres-M", "AT-10000Metres-M", "AT-200Metres-M", "AT-100Metres-M"),
    kalman_mu       = c(2.20, 1.05, 2.20, 1.05),
    days_since_last = c(35.0, 20.0, 35.0, 20.0)
  )
  tgt <- data.table::data.table(athlete_id = c("almgren", "sprinter"), event_id = c("AT-10000Metres-M", "AT-100Metres-M"))
  tr_on  <- compute_adjacent_event_transfer(elo, target = tgt, kalman = kal, unblock_tactical_kalman = TRUE)
  tr_off <- compute_adjacent_event_transfer(elo, target = tgt, kalman = kal, unblock_tactical_kalman = FALSE)
  data.table::setkey(tr_on, athlete_id); data.table::setkey(tr_off, athlete_id)
  # 10,000m (tactical) lifted by recent 5000m (w = 0.88 >= 0.70): 2.20 - 0.10 = 2.10
  expect_equal(tr_on["almgren", eff_kalman_mu], 2.10, tolerance = 1e-8)
  expect_equal(tr_off["almgren", eff_kalman_mu], 1.05, tolerance = 1e-8)
  # 100m (non-tactical) stays untouched at its own recent Kalman state
  expect_equal(tr_on["sprinter", eff_kalman_mu], 1.05, tolerance = 1e-8)
})

test_that("fit_plackett_luce and predict_plackett_luce support fixed Stage-1 offset without anchor shrinkage", {
  set.seed(77)
  n_races <- 100L; k_field <- 8L
  df <- data.table::rbindlist(lapply(seq_len(n_races), function(r) {
    s1 <- rnorm(k_field, sd = 1.8)
    x_res <- rnorm(k_field)
    s_true <- s1 + 0.6 * x_res
    gumbel <- -log(-log(runif(k_field, 1e-9, 1 - 1e-9)))
    data.table::data.table(race_id = paste0("r", r), athlete_id = paste0("a", seq_len(k_field)),
                           s1 = s1, x_res = x_res, place = rank(-(s_true + gumbel), ties.method = "first"))
  }))
  mod <- fit_plackett_luce(as.matrix(df[, .(x_res)]), df$race_id, df$place, l2 = 2.0, offset = df$s1)
  expect_equal(mod$convergence, 0L)
  expect_gt(mod$weights[["x_res"]], 0.3)
  expect_lt(mod$weights[["x_res"]], 1.0)
  pr <- predict_plackett_luce(mod, as.matrix(df[1:16, .(x_res)]), df$race_id[1:16],
                              df$athlete_id[1:16], offset = df$s1[1:16])
  expect_equal(pr[, sum(p_gold), by = race_id]$V1, c(1.0, 1.0), tolerance = 1e-8)
  expect_equal(pr[, sum(p_medal), by = race_id]$V1, c(3.0, 3.0), tolerance = 1e-7)
})
