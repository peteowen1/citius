#' Look up major athletics venues via shared `sportweather`
#'
#' Resolves athletics stadium names or meet aliases (e.g. `"Hayward Field"`,
#' `"Weltklasse Zurich"`, `"Tokyo 2025"`, `"LA 2028"`) against the shared
#' `sportweather` athletics venue registry, returning coordinates, elevation,
#' roof type, and local IANA timezone as a `data.table`.
#'
#' @param venues Character vector of stadium names or aliases.
#' @return A `data.table` with columns `query`, `venue`, `country`, `lat`,
#'   `lon`, `elevation_m`, `roof_type`, `timezone`, and `found`.
#' @seealso [athletics_weather_physics()], [athletics_meet_weather()]
#' @export
athletics_venue_lookup <- function(venues) {
  sw_pkg <- "sportweather"
  if (!nzchar(system.file(package = sw_pkg))) {
    cli::cli_abort("Package {.pkg sportweather} (>= 0.2.0) is required for {.fn athletics_venue_lookup}.")
  }
  q <- as.character(venues)
  if (!length(q)) {
    return(data.table::data.table(
      query = character(),
      venue = character(),
      country = character(),
      lat = numeric(),
      lon = numeric(),
      elevation_m = numeric(),
      roof_type = character(),
      timezone = character(),
      found = logical()
    ))
  }
  lu <- getExportedValue(sw_pkg, "sw_lookup_venue")(q, sport = "athletics")
  data.table::data.table(
    query = q,
    venue = as.character(lu$venue),
    country = as.character(lu$country),
    lat = as.numeric(lu$lat),
    lon = as.numeric(lu$lon),
    elevation_m = as.numeric(lu$elevation_m),
    roof_type = as.character(lu$roof_type),
    timezone = as.character(lu$timezone),
    found = !is.na(lu$venue) & nzchar(as.character(lu$venue))
  )
}

#' Atmospheric physics for athletics venues via shared `sportweather`
#'
#' Computes standard moist-air density (`air_density_kgm3`), aerodynamic carry
#' index (`carry_index = 1.225 / rho`), wind disruption (`wind_disruption`),
#' and wet-bulb heat stress (`heat_stress_c`) via the shared `sportweather`
#' physics formulas. This is a pure physical/meteorological utility with no
#' fitted mark-adjustment parameters; empirical performance adjustments remain
#' in [fit_altitude_effect()] and [adjust_conditions()].
#'
#' @param temp_c Air temperature in degrees Celsius.
#' @param rel_humidity Relative humidity in percent (`0-100`).
#' @param wind_kmh Sustained wind speed in km/h.
#' @param wind_gust_kmh Optional wind gust speed in km/h (`NA_real_` to ignore).
#' @param elevation_m Venue elevation in metres above sea level.
#' @param pressure_hpa Optional barometric surface pressure in hPa (`NA_real_`
#'   derives standard-atmosphere pressure from `elevation_m`).
#' @param roof_type Venue roof classification (`"open"`, `"retractable"`, or
#'   `"indoor"`).
#' @return A `data.table` with columns `air_density_kgm3`, `carry_index`,
#'   `wind_disruption`, and `heat_stress_c`.
#' @seealso [athletics_venue_lookup()], [athletics_meet_weather()]
#' @export
athletics_weather_physics <- function(temp_c,
                                      rel_humidity = 50,
                                      wind_kmh = 0,
                                      wind_gust_kmh = NA_real_,
                                      elevation_m = 0,
                                      pressure_hpa = NA_real_,
                                      roof_type = "open") {
  sw_pkg <- "sportweather"
  if (!nzchar(system.file(package = sw_pkg))) {
    cli::cli_abort("Package {.pkg sportweather} (>= 0.2.0) is required for {.fn athletics_weather_physics}.")
  }
  if (!length(temp_c)) {
    return(data.table::data.table(
      air_density_kgm3 = numeric(),
      carry_index = numeric(),
      wind_disruption = numeric(),
      heat_stress_c = numeric()
    ))
  }
  air <- getExportedValue(sw_pkg, "sw_air_density_index")(
    temp_c = temp_c,
    pressure_hpa = pressure_hpa,
    rel_humidity = rel_humidity,
    elevation_m = elevation_m
  )
  wh <- getExportedValue(sw_pkg, "sw_wind_heat_stress")(
    temp_c = temp_c,
    rel_humidity = rel_humidity,
    wind_kmh = wind_kmh,
    wind_gust_kmh = wind_gust_kmh,
    roof_type = roof_type
  )
  data.table::data.table(
    air_density_kgm3 = as.numeric(air$air_density_kgm3),
    carry_index = as.numeric(air$carry_index),
    wind_disruption = as.numeric(wh$wind_disruption),
    heat_stress_c = as.numeric(wh$heat_stress_c)
  )
}

#' Fetch athletics meet session weather via shared `sportweather`
#'
#' Resolves a stadium in `sportweather`'s athletics registry and fetches the
#' Open-Meteo weather window + atmospheric physics using the shared cross-verse
#' Parquet cache (`sportweather::sw_cache_dir()`).
#'
#' @param venue Stadium name or meet alias (e.g. `"Hayward Field"`, `"Letzigrund"`).
#' @param session_local Session start timestamp in local stadium time (or UTC
#'   when `is_utc = TRUE`), e.g. `"2027-07-10 19:00"`.
#' @param is_utc Logical; set `TRUE` if `session_local` is already in UTC.
#' @param duration_hours Session window length in hours (default `3L`).
#' @param pre_rain_hours Pre-session rainfall lookback in hours (default `6L`).
#' @param mode Open-Meteo fetch mode (`"auto"`, `"archive"`, `"forecast"`, or
#'   `"historical_forecast"`).
#' @param cache_dir Optional cache directory; defaults to
#'   `sportweather::sw_cache_dir()`.
#' @param forecast_ttl_hours Cache TTL in hours for forecast files (default `2`).
#' @return A 1-row `data.table` of session weather and atmospheric physics, or
#'   an empty `data.table` when no hourly weather is returned.
#' @seealso [athletics_venue_lookup()], [athletics_weather_physics()]
#' @export
athletics_meet_weather <- function(venue,
                                   session_local,
                                   is_utc = FALSE,
                                   duration_hours = 3L,
                                   pre_rain_hours = 6L,
                                   mode = c("auto", "archive", "forecast", "historical_forecast"),
                                   cache_dir = NULL,
                                   forecast_ttl_hours = 2) {
  sw_pkg <- "sportweather"
  if (!nzchar(system.file(package = sw_pkg))) {
    cli::cli_abort("Package {.pkg sportweather} (>= 0.2.0) is required for {.fn athletics_meet_weather}.")
  }
  mode <- match.arg(mode)
  cdir <- if (is.null(cache_dir)) getExportedValue(sw_pkg, "sw_cache_dir")() else cache_dir
  res <- getExportedValue(sw_pkg, "sw_fetch_kickoff_window")(
    venue = venue,
    kickoff_local = session_local,
    sport = "athletics",
    pre_rain_hours = as.integer(pre_rain_hours),
    duration_hours = as.integer(duration_hours),
    is_utc = isTRUE(is_utc),
    mode = mode,
    cache_dir = cdir,
    forecast_ttl_hours = as.numeric(forecast_ttl_hours)
  )
  if (is.null(res) || !nrow(res)) {
    return(data.table::data.table())
  }
  data.table::as.data.table(res)
}
