test_that("athletics_venue_lookup resolves major championships & Diamond League venues", {
  skip_if_not_installed("sportweather")

  queries <- c(
    "Hayward Field",
    "Weltklasse Zurich",
    "Tokyo 2025",
    "LA 2028",
    "Bislett Games",
    "Doha Diamond League",
    "Unknown Nonexistent Stadium"
  )
  expect_warning(
    out <- athletics_venue_lookup(queries),
    "not matched"
  )

  expect_s3_class(out, "data.table")
  expect_equal(nrow(out), length(queries))
  expect_equal(out$found, c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(out$venue[1:6], c(
    "Hayward Field",
    "Letzigrund",
    "Japan National Stadium",
    "Los Angeles Memorial Coliseum",
    "Bislett Stadium",
    "Khalifa International Stadium"
  ))
  expect_true(all(is.finite(out$lat[1:6]) & is.finite(out$lon[1:6])))
  expect_gt(out$elevation_m[2], 350) # Zurich Letzigrund ~408m
  expect_equal(nrow(athletics_venue_lookup(character())), 0L)
})

test_that("athletics_weather_physics obeys atmospheric density and heat-stress invariants", {
  skip_if_not_installed("sportweather")

  # Sea-level cool London vs elevated Lausanne (595m) vs hot humid Doha
  out <- athletics_weather_physics(
    temp_c = c(18, 18, 35),
    rel_humidity = c(60, 55, 70),
    wind_kmh = c(10, 10, 15),
    elevation_m = c(8, 595, 14)
  )

  expect_s3_class(out, "data.table")
  expect_equal(nrow(out), 3L)
  # Higher elevation has lower air density & higher aerodynamic carry
  expect_lt(out$air_density_kgm3[2], out$air_density_kgm3[1] - 0.05)
  expect_gt(out$carry_index[2], out$carry_index[1] + 0.05)
  # Hot humid Doha has materially higher wet-bulb heat stress than cool London
  expect_gt(out$heat_stress_c[3], out$heat_stress_c[1] + 14)
  expect_equal(nrow(athletics_weather_physics(numeric())), 0L)
})

test_that("athletics_meet_weather delegates to sportweather::sw_fetch_kickoff_window with shared cache", {
  skip_if_not_installed("sportweather")

  captured <- list()
  testthat::local_mocked_bindings(
    sw_fetch_kickoff_window = function(venue, kickoff_local, sport, pre_rain_hours,
                                       duration_hours, is_utc, mode, cache_dir,
                                       forecast_ttl_hours) {
      captured <<- list(
        venue = venue,
        kickoff_local = kickoff_local,
        sport = sport,
        duration_hours = duration_hours,
        mode = mode,
        cache_dir = cache_dir
      )
      data.frame(
        venue = "Hayward Field",
        temp_mean_c = 24.5,
        wind_mean_kmh = 9.0,
        air_density_kgm3 = 1.165,
        carry_index = 1.052,
        heat_stress_c = 17.8,
        stringsAsFactors = FALSE
      )
    },
    .package = "sportweather"
  )

  res <- athletics_meet_weather("Hayward Field", "2027-07-05 19:00", mode = "forecast")
  expect_s3_class(res, "data.table")
  expect_equal(nrow(res), 1L)
  expect_equal(captured$sport, "athletics")
  expect_equal(captured$mode, "forecast")
  expect_true(is.character(captured$cache_dir) && nzchar(captured$cache_dir))
  expect_equal(res$venue, "Hayward Field")
  expect_equal(res$temp_mean_c, 24.5)
})
