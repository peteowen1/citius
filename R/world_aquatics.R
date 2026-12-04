#' World Aquatics Open API & Swimming Lap-Split Pacing Features
#'
#' Zero-auth client for the official World Aquatics competitions API
#' (`api.worldaquatics.com/fina/competitions`, 4,380+ competitions) plus
#' 50m/100m lap-split pacing feature builders (negative-split index and
#' closing-lap velocity ratio) for championship heat-to-final progression.
#'
#' @name world-aquatics
NULL

#' Fetch competitions from the official World Aquatics API
#'
#' @param discipline Discipline code (`"SW"` = Swimming, `"OW"` = Open Water,
#'   `"DV"` = Diving, etc.; default `"SW"`).
#' @param page Zero-indexed page number (default `0L`).
#' @param page_size Number of competitions per page (default `50L`).
#' @return A `data.frame` with `comp_id`, `name`, `date_from`, `date_to`,
#'   `country`, and `city`.
#' @export
fetch_world_aquatics_competitions <- function(discipline = "SW",
                                              page = 0L,
                                              page_size = 50L) {
  url <- sprintf(
    "https://api.worldaquatics.com/fina/competitions?pageSize=%d&page=%d&discipline=%s",
    as.integer(page_size), as.integer(page), utils::URLencode(as.character(discipline))
  )
  req <- httr2::request(url) |>
    httr2::req_headers(`User-Agent` = "citiusverse/1.0 (non-commercial research)") |>
    httr2::req_timeout(20) |>
    httr2::req_error(is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  if (httr2::resp_status(resp) != 200L) {
    return(data.frame(
      comp_id = integer(), name = character(),
      date_from = as.Date(character()), date_to = as.Date(character()),
      country = character(), city = character(),
      stringsAsFactors = FALSE
    ))
  }
  js <- jsonlite::fromJSON(httr2::resp_body_string(resp), flatten = TRUE)
  cnt <- js$content
  if (is.null(cnt) || nrow(cnt) == 0L) {
    return(data.frame(
      comp_id = integer(), name = character(),
      date_from = as.Date(character()), date_to = as.Date(character()),
      country = character(), city = character(),
      stringsAsFactors = FALSE
    ))
  }
  get_col <- function(nm, def = NA_character_) {
    if (nm %in% names(cnt)) cnt[[nm]] else rep(def, nrow(cnt))
  }
  data.frame(
    comp_id   = as.integer(get_col("id", NA_integer_)),
    name      = as.character(get_col("name")),
    date_from = as.Date(substr(as.character(get_col("dateFrom")), 1L, 10L)),
    date_to   = as.Date(substr(as.character(get_col("dateTo")), 1L, 10L)),
    country   = as.character(get_col("location.countryName")),
    city      = as.character(get_col("location.city")),
    stringsAsFactors = FALSE
  )
}

#' Compute lap-by-lap pacing & negative-split features from swimming splits
#'
#' Quantifies whether a swimmer finishes faster than they go out (negative
#' split) or fades on the closing 50m/100m — a high-signal championship
#' heat-to-final indicator (athletes cruising/negative-splitting in heats have
#' significantly more reserve in finals than front-running faders).
#'
#' @param splits_df Data frame with `race_id`, `athlete_id`, `lap_num`
#'   (1, 2, ..., K), and `lap_time_sec` (positive numeric seconds per lap).
#' @return A `data.frame` keyed by `(race_id, athlete_id)` with `n_laps`,
#'   `total_time_sec`, `first_half_sec`, `second_half_sec`,
#'   `negative_split_ratio` (`(second_half - first_half) / total_time_sec`;
#'   `< 0` = faster second half), and `closing_lap_ratio`
#'   (`last_lap / mean_non_opening_lap`, excluding dive-assisted lap 1).
#' @export
compute_pacing_split_features <- function(splits_df) {
  df <- as.data.frame(splits_df)
  if (nrow(df) == 0L) {
    return(data.frame(
      race_id = character(), athlete_id = character(), n_laps = integer(),
      total_time_sec = numeric(), first_half_sec = numeric(),
      second_half_sec = numeric(), negative_split_ratio = numeric(),
      closing_lap_ratio = numeric(), stringsAsFactors = FALSE
    ))
  }
  df$lap_num <- as.integer(df$lap_num)
  df$lap_time_sec <- as.numeric(df$lap_time_sec)
  df <- df[is.finite(df$lap_time_sec) & df$lap_time_sec > 0, , drop = FALSE]
  df <- df[order(df$race_id, df$athlete_id, df$lap_num), , drop = FALSE]

  grp <- paste(df$race_id, df$athlete_id, sep = "||")
  parts <- split(df, grp)
  rows <- lapply(parts, function(g) {
    k <- nrow(g)
    tot <- sum(g$lap_time_sec)
    if (k < 2L) {
      return(data.frame(
        race_id = as.character(g$race_id[1L]),
        athlete_id = as.character(g$athlete_id[1L]),
        n_laps = k, total_time_sec = tot,
        first_half_sec = NA_real_, second_half_sec = NA_real_,
        negative_split_ratio = NA_real_, closing_lap_ratio = NA_real_,
        stringsAsFactors = FALSE
      ))
    }
    h <- floor(k / 2L)
    fh <- sum(g$lap_time_sec[seq_len(h)])
    sh <- sum(g$lap_time_sec[(k - h + 1L):k])
    neg_ratio <- (sh - fh) / tot
    # Exclude dive-assisted lap 1 when computing closing-lap fade/kick ratio
    non_open <- g$lap_time_sec[-1L]
    close_ratio <- g$lap_time_sec[k] / mean(non_open)
    data.frame(
      race_id = as.character(g$race_id[1L]),
      athlete_id = as.character(g$athlete_id[1L]),
      n_laps = k,
      total_time_sec = tot,
      first_half_sec = fh,
      second_half_sec = sh,
      negative_split_ratio = neg_ratio,
      closing_lap_ratio = close_ratio,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
