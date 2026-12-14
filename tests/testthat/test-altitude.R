test_that("fit_altitude_effect recovers positive sprint drag gain and negative distance hypoxia", {
  set.seed(42)
  # Synthetic panel: 250 sprinters and 250 distance runners across sea level to 2400m
  mk_panel <- function(ev, n_ath, c_drag_true, c_hyp_true) {
    ids <- paste0(ev, "_", seq_len(n_ath))
    rows <- lapply(ids, function(id) {
      base_p <- rnorm(1, -2.4, 0.03)
      alts <- sample(c(50, 120, 400, 900, 1400, 1800, 2300), 6, replace = TRUE)
      dh <- pmax(0, alts - 200)
      eff <- c_drag_true * (1 - exp(-dh / 8500)) + c_hyp_true * ((dh / 1000)^1.5)
      data.table::data.table(
        athlete_id = id, event_id = ev, alt_m = alts,
        perf = base_p + eff + rnorm(6, 0, 0.004)
      )
    })
    data.table::rbindlist(rows)
  }
  d <- data.table::rbindlist(list(
    mk_panel("AT-100Metres-M", 250L, 0.06, -0.003),
    mk_panel("AT-5000Metres-M", 250L, -0.25, -0.005),
    mk_panel("AT-Marathon-M", 150L, -0.20, 0.0)
  ))

  m_phys <- fit_altitude_effect(d, method = "physics", h0 = 200, min_n = 200L, min_high = 50L)
  expect_s3_class(m_phys, "citius_altitude")

  # Sea-level (<= 200m) and NA are strictly 0
  expect_equal(altitude_effect(c(0, 100, 200, NA_real_), "AT-100Metres-M", m_phys),
               c(0, 0, 0, 0))
  # Road is excluded by default -> strictly 0
  expect_equal(altitude_effect(2000, "AT-Marathon-M", m_phys), 0)

  # Sprint at 1800m is positive; distance at 1800m is negative
  e_sp <- altitude_effect(1800, "AT-100Metres-M", m_phys)
  e_di <- altitude_effect(1800, "AT-5000Metres-M", m_phys)
  expect_gt(e_sp, 0.003)
  expect_lt(e_di, -0.03)

  # Round-trip adjust_altitude + project_altitude preserves sea-level -> venue consistency
  adj <- adjust_altitude(d[event_id == "AT-100Metres-M" & alt_m == 1800], m_phys)
  expect_equal(adj$altitude_adj, rep(e_sp, nrow(adj)), tolerance = 1e-12)
  ab <- data.table::data.table(athlete_id = "a1", event_id = "AT-100Metres-M", ability = -2.35)
  proj <- project_altitude(ab, m_phys, venue_alt_m = 1800)
  expect_equal(proj$ability, -2.35 + e_sp, tolerance = 1e-12)
})

test_that("estimate_ability seamlessly consumes physics calibration$altitude", {
  h <- synthetic_history(n_athletes = 12, n_each = 20)
  h[, alt_m := ifelse(athlete_id == "1", 2000, 50)]
  alt_mod <- data.table::data.table(
    event_id = "AT-100Metres-M", family = "sprint", sex = "M",
    c_drag = 0.08, c_hyp = 0.0, h0 = 200, n_high = 500L, n = 2000L
  )
  expected_shift <- altitude_effect(2000, "AT-100Metres-M", alt_mod)
  base <- estimate_ability(h)
  adj  <- estimate_ability(h, calibration = list(altitude = alt_mod))
  data.table::setkey(base, athlete_id); data.table::setkey(adj, athlete_id)
  expect_equal(adj["1"]$ability_raw - base["1"]$ability_raw, -expected_shift, tolerance = 1e-6)
  expect_equal(adj[athlete_id != "1"]$ability_raw, base[athlete_id != "1"]$ability_raw, tolerance = 1e-12)
})
