#' Fetch an athlete's OFFICIAL biographical data from World Athletics
#'
#' [athletics_athlete_profile()] reads the community wrapper's
#' (`worldathletics.nimarion.de`) `/athletes/{id}` route. This is a
#' different, first-party source: the JSON service behind the athlete pages
#' on `worldathletics.org`,
#' `https://sdp-wa-proxy.worldathletics.org/athlete-profile/{id}`. It returns
#' the athlete's registered name split into first and last name, exactly as
#' World Athletics itself records it.
#'
#' Until the site was rebuilt (about 15 Dec 2026) this function read a
#' `__NEXT_DATA__` block from `worldathletics.org/athletes/-/-{id}`. That
#' address now answers 403 and the block is gone from every page. The athlete
#' page itself moved to `/en/athletes/{name}-{id}` and carries only rendered
#' markup, so the JSON service is read directly.
#'
#' Built to close a real bug: a name-string sanity check searched literally
#' for `"Mondo Duplantis"` and `"Sydney McLaughlin"` and found neither,
#' because those are not the athletes' registered names -- the corpus (and
#' this endpoint) has `"Armand Duplantis"` (Mondo is a nickname, which this
#' source returns separately as `other_name`). Looking athletes up by
#' `athlete_id` through this function sidesteps name-string guessing
#' entirely.
#'
#' This is the tool for ONE athlete or a handful. The service reports a
#' request budget that looks shared across callers, so do not loop it over
#' the corpus.
#'
#' @param athlete_id World Athletics athlete id (the same `athlete_id`/`aaId`
#'   used throughout this package and the corpus). One positive whole number.
#' @return A one-row `data.table`. The columns the old page gave:
#'   `athlete_id`, `family_name` (upper case, as the source sends it),
#'   `given_name`, `country_code`, `country_name`, `birthdate`, `sex`
#'   (`"M"`/`"W"`/`"X"` from the source's `m`/`w`/`x`, `NA` for anything
#'   else), `iaaf_id`. **`country_name` and `iaaf_id` are always `NA`**: the
#'   rebuilt source does not send them, and they are kept only so existing
#'   callers keep their columns. Then the fields the new source adds:
#'   `birth_date_raw` (the date string as sent), `birth_date_validity` (the
#'   source's own flag; `"D"` on every full date seen so far), `other_name`,
#'   `active`, `pronunciation_file`, `representative_type`.
#'
#'   `birthdate` is filled only when `birth_date_validity` is `"D"`. An
#'   athlete with no known date comes back with both fields empty (measured
#'   20 Dec 2026). What the source sends for a date known only to the year
#'   has not been seen, so anything other than `"D"` leaves `birthdate` `NA`
#'   and keeps the raw string in `birth_date_raw` rather than risk a made-up
#'   1 January.
#'
#'   The whole parsed response (personal bests, honours, rankings, results
#'   list and the rest) is attached as attribute `"profile"`, so nothing the
#'   source sends is thrown away.
#'
#'   Zero rows if the athlete id does not resolve -- but check attribute
#'   `"fetch_ok"` before treating a zero-row result as "this id doesn't
#'   exist". `fetch_ok = TRUE` means the service itself said the athlete was
#'   not found (a 404 carrying its "Athlete {id} not found." message).
#'   `fetch_ok = FALSE` means the answer could not be confirmed: any other
#'   404 (the route moved, an empty body), a success status whose body is not
#'   the expected JSON (a block page), or a profile for a different id than
#'   the one asked for. Attribute `"fetch_reason"` says which. The two cases
#'   must stay apart because the realistic caller resolves many ids in a
#'   loop: a mid-run block, or a moved route, would otherwise read every
#'   later athlete as "does not exist".
#' @examples
#' \dontrun{
#' athletics_athlete_official_profile(14679502)
#' }
#' @export
athletics_athlete_official_profile <- function(athlete_id) {
  id_num <- suppressWarnings(as.numeric(athlete_id))
  # A logical is refused by name: as.numeric(TRUE) is 1, a real-looking id.
  if (is.logical(athlete_id) || length(id_num) != 1L || is.na(id_num) || id_num < 1 || id_num != floor(id_num) ||
      id_num > .Machine$integer.max) {
    cli::cli_abort("{.arg athlete_id} must be one positive whole number, not {.val {athlete_id}}.")
  }
  athlete_id <- as.integer(id_num)
  url <- paste0("https://sdp-wa-proxy.worldathletics.org/athlete-profile/", athlete_id)

  resp <- .wa_profile_http(url)
  status <- resp$status
  parsed <- tryCatch(
    jsonlite::fromJSON(resp$text, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (status == 404L) {
    # Two different 404s were measured on 20 Dec 2026. An unknown athlete gets
    # a JSON body whose detail reads "Athlete 1 not found."; a wrong path gets
    # an empty body. Only the first is the service answering the question.
    detail <- if (is.list(parsed)) .wa_chr(parsed$detail) else NA_character_
    said_not_found <- !is.na(detail) &&
      grepl(paste0("^Athlete ", athlete_id, " not found"), detail)
    if (said_not_found) return(.empty_official_profile_dt(fetch_ok = TRUE))
    cli::cli_warn(c(
      "{.url {url}} answered 404 without the service's own \"Athlete not found\" message.",
      i = "The route may have moved. Treating as UNCONFIRMED, not \"athlete not found\" -- check attr(result, \"fetch_ok\")."
    ))
    return(.empty_official_profile_dt(
      fetch_ok = FALSE,
      fetch_reason = "404 without the service's athlete-not-found message"
    ))
  }
  if (status >= 400L) {
    cli::cli_abort("Request to {.url {url}} failed with status {status}.")
  }

  bd <- if (is.list(parsed)) parsed$basicData else NULL
  # `[["id"]]`, not `$id`: `$` on a list also matches a key that merely starts
  # with "id".
  if (!is.list(bd) || is.null(bd[["id"]])) {
    cli::cli_warn(c(
      "{.url {url}} answered {status} but the body is not an athlete profile.",
      i = "Usually a block page served with a success status. Treating as UNCONFIRMED -- check attr(result, \"fetch_ok\")."
    ))
    return(.empty_official_profile_dt(
      fetch_ok = FALSE,
      fetch_reason = "success status but no athlete profile in the body"
    ))
  }
  sent_id <- .wa_chr(bd[["id"]])
  got_id <- suppressWarnings(as.integer(sent_id))
  if (is.na(got_id) || got_id != athlete_id) {
    cli::cli_warn("{.url {url}} returned a profile for athlete {.val {sent_id}}, not {athlete_id}. Treating as UNCONFIRMED.")
    return(.empty_official_profile_dt(
      fetch_ok = FALSE,
      fetch_reason = "profile is for a different athlete id"
    ))
  }

  ed <- if (is.list(parsed$extendedData)) parsed$extendedData else list()
  raw_date <- .wa_chr(bd$ISOBirthDate)
  validity <- .wa_chr(bd$birthDateValidity)
  # Explicit format: a bare as.Date() guesses one from the string.
  bday <- as.Date(NA)
  if (!is.na(raw_date) && identical(validity, "D") &&
      grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", raw_date)) {
    bday <- as.Date(raw_date, format = "%Y-%m-%d")
  }
  sex_map <- c(m = "M", w = "W", x = "X")
  sex <- unname(sex_map[tolower(.wa_chr(bd$genderCode))])
  active <- ed$active
  rep_type <- ed$representativeType
  # representativeType has only been seen empty; keep whatever arrives as text.
  rep_type <- if (is.null(rep_type) || length(rep_type) == 0L) {
    NA_character_
  } else if (is.list(rep_type)) {
    as.character(jsonlite::toJSON(rep_type, auto_unbox = TRUE))
  } else {
    as.character(rep_type[[1]])
  }

  out <- data.table::data.table(
    athlete_id   = athlete_id,
    family_name  = .wa_chr(bd$lastName),
    given_name   = .wa_chr(bd$firstName),
    country_code = .wa_chr(bd$nationalityCode),
    country_name = NA_character_,
    birthdate    = bday,
    sex          = if (length(sex) == 1L) sex else NA_character_,
    iaaf_id      = NA_integer_,
    birth_date_raw       = raw_date,
    birth_date_validity  = validity,
    other_name           = .wa_chr(ed$otherName),
    active               = if (is.logical(active) && length(active) == 1L) active else NA,
    pronunciation_file   = .wa_chr(ed$pronunciationFileName),
    representative_type  = rep_type
  )
  data.table::setattr(out, "fetch_ok", TRUE)
  data.table::setattr(out, "fetch_reason", NA_character_)
  data.table::setattr(out, "profile", parsed)
  out[]
}

#' The one network call of the official-profile adapter
#'
#' Kept apart from [citius_get_json()] on purpose: that helper returns `NULL`
#' for every 404, and this adapter has to read the 404's body to tell "the
#' service says this athlete does not exist" from "the route is gone".
#' Tests replace this function to run offline.
#'
#' @param url Full request URL.
#' @param max_tries,throttle As in [citius_get_json()].
#' @return `list(status, text)`.
#' @keywords internal
#' @noRd
.wa_profile_http <- function(url, max_tries = 4L, throttle = 0.5) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, "citius R package (https://github.com/peteowen1/citius)")
  req <- httr2::req_headers(req, Accept = "application/json")
  req <- httr2::req_timeout(req, 60)
  req <- httr2::req_throttle(req, rate = 1 / throttle)
  req <- httr2::req_retry(
    req,
    max_tries = max_tries,
    is_transient = function(resp) httr2::resp_status(resp) %in% c(408, 425, 429, 500, 502, 503, 504)
  )
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  text <- if (httr2::resp_has_body(resp)) httr2::resp_body_string(resp) else ""
  list(status = httr2::resp_status(resp), text = text)
}

.empty_official_profile_dt <- function(fetch_ok = TRUE, fetch_reason = NA_character_) {
  out <- data.table::data.table(
    athlete_id = integer(), family_name = character(), given_name = character(),
    country_code = character(), country_name = character(),
    birthdate = as.Date(character()), sex = character(), iaaf_id = integer(),
    birth_date_raw = character(), birth_date_validity = character(),
    other_name = character(), active = logical(),
    pronunciation_file = character(), representative_type = character()
  )
  data.table::setattr(out, "fetch_ok", fetch_ok)
  data.table::setattr(out, "fetch_reason", fetch_reason)
  out
}
