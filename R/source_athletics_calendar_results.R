#' Full results of one World Athletics competition, from its own results page
#'
#' World Athletics' public results page for a competition
#' (`/en/competitions/calendar-results/results/{id}`). The site was rebuilt
#' about 15 Dec 2026; the page no longer carries a `__NEXT_DATA__` script, and
#' its HTML only ever holds the first day of a meet. Each day is served by the
#' request the page itself makes when a day is picked: a POST to the page's
#' own address naming the site function `getCompetitionResultsView`, with the
#' body `[competition_id, day]`. This function makes that request once per
#' day and stacks the days.
#'
#' @section How the request is found:
#' The POST must carry the id of the site function in a `next-action` header.
#' That id is not in the page; it sits in one of the script files the page
#' lists, and it is expected to change when the site is redeployed. So it is
#' looked up by the function's name (`getCompetitionResultsView`) in those
#' script files, kept for the rest of the R session, and looked up again once
#' if the site answers "Server action not found" (HTTP 404). A lookup that
#' finds nothing aborts: that means the site changed shape, not that the meet
#' has no results.
#'
#' @section Measured 20 Dec 2026:
#' - A four-day meet (7244112) returned 1 + 104 + 60 + 28 = 193 rows over its
#'   four days, the same count the community mirror holds. A one-day meet
#'   (7247775) returned 309 rows, also the mirror's count.
#' - A day past the last one, and a competition id that does not exist, both
#'   answer HTTP 200 with an empty view (`1:null`).
#' - A competition with no results posted answers with its header and no days.
#' - The 2025 World Championships (7190593) returned 3,153 rows over 9 days,
#'   the mirror's count. Relay rows there carry no member list.
#' - A wrong function id answers HTTP 404 "Server action not found.".
#' - A GET of the page with `?day=2` returns day 1: the page is prerendered
#'   and ignores the query.
#' - Wind for a track race is given once per race; wind for a jump is given
#'   per athlete. `wind` holds whichever applies and `wind_scope` says which.
#'
#' @section Fields the rebuilt site no longer serves:
#' `race_id`, `race_number`, `athlete_iaaf_id`, `meet_code` and `remark` are
#' kept as columns for callers written against the old shape, and are always
#' `NA`. `event_id` is now the page's discipline id. `comp_start` and
#' `comp_end` are the first and last day the page lists. Relay rows carry the
#' team name in `athlete_name` and no `athlete_id`.
#'
#' @section Honest failure reporting:
#' The `fetch_ok` attribute is `TRUE` only when every day was answered and
#' each answer was for the day asked. A confirmed empty answer (no such
#' competition, or no results posted) is zero rows with `fetch_ok = TRUE`. A
#' day that could not be read, or a view for a different day than the one
#' asked, gives `fetch_ok = FALSE` with the reason in `fetch_reason`, and the
#' rows of the days that were read. Server errors other than 404 abort.
#'
#' @param competition_id World Athletics competition id, e.g. `7214476`.
#' @param throttle Seconds to wait between days of a multi-day meet.
#' @return A `data.table`, one row per athlete (or relay team) per race, with
#'   attributes `fetch_ok`, `fetch_reason` and `days` (days listed by the
#'   page). Old columns first: `competition_id`, `comp_name`, `venue`,
#'   `comp_start`, `comp_end`, `meet_code`, `event_name`, `event_id`,
#'   `sex_code`, `is_relay`, `round`, `race_id`, `race_number`, `race_date`,
#'   `athlete_id`, `athlete_name`, `athlete_iaaf_id`, `birthdate`,
#'   `nationality`, `mark`, `place`, `points`, `wind`, `records`, `remark`.
#'   Then the new ones: `day`, `group_heading`, `discipline_name`,
#'   `discipline_code`, `round_label`, `heat_number`, `race_ref`, `wind_scope`,
#'   `unit_wind`, `first_name`, `last_name`, `birth_year`, `athlete_url`,
#'   `result_numeric`, `rank_display_order`, `qualified`, `relay_members`.
#' @examples
#' \dontrun{
#' r <- athletics_calendar_results(7214476)
#' attr(r, "fetch_ok")
#' }
#' @export
athletics_calendar_results <- function(competition_id, throttle = 0.5) {
  competition_id <- suppressWarnings(as.integer(competition_id))
  if (length(competition_id) != 1L || is.na(competition_id) || competition_id < 1L) {
    cli::cli_abort("{.arg competition_id} must be one positive whole number.")
  }

  first_day <- 1L
  first <- .wa_results_day(competition_id, first_day)
  # A meet whose opening day has no results lists its days from 2 up, and asking
  # for day 1 is answered with the later day (measured 22 Dec 2026, competition
  # 7248910). Start from the first day the page does list. When day 1 IS listed,
  # being served another day stays a failure.
  if (first$state == "failed" && length(first$listed) && !1L %in% first$listed) {
    first_day <- min(first$listed)
    first <- .wa_results_day(competition_id, first_day)
  }
  if (first$state == "empty") return(.empty_calendar_results_dt(fetch_ok = TRUE))
  if (first$state != "ok") {
    cli::cli_warn("Results for competition {competition_id} could not be read: {first$reason}.")
    out <- .empty_calendar_results_dt(fetch_ok = FALSE)
    data.table::setattr(out, "fetch_reason", first$reason)
    return(out)
  }

  day_values <- vapply(first$view$dayOptions %||% list(),
                       function(d) as.character(d$value %||% NA_character_), character(1))
  days <- suppressWarnings(as.integer(day_values))
  # A day the page lists but that cannot be read as a day number would be
  # skipped without a word, and the meet would come back short and "ok".
  unread_days <- sum(is.na(days))
  days <- sort(unique(days[!is.na(days)]))
  if (!length(days)) days <- first_day

  views <- list(first$view)
  names(views) <- as.character(first_day)
  reasons <- character()
  if (unread_days > 0L) {
    reasons <- sprintf("%d day(s) listed by the page could not be read as day numbers", unread_days)
  }
  for (d in setdiff(days, first_day)) {
    if (throttle > 0) Sys.sleep(throttle)
    got <- .wa_results_day(competition_id, d)
    if (got$state == "ok" && !length(got$view$groups)) {
      reasons <- c(reasons, sprintf("day %d: listed by the page but served with no races", d))
    } else if (got$state == "ok") {
      views[[as.character(d)]] <- got$view
    } else {
      # A day the page itself lists but will not serve is a gap, not an
      # answer: report it, never fold it into a clean result.
      reasons <- c(reasons, sprintf("day %d: %s", d,
                                    if (got$state == "empty") "listed by the page but served empty" else got$reason))
    }
  }

  dt <- data.table::rbindlist(
    lapply(names(views), function(d) .wa_results_parse_view(views[[d]], as.integer(d))),
    use.names = TRUE, fill = TRUE
  )

  fetch_ok <- !length(reasons)
  if (!fetch_ok) {
    cli::cli_warn(c("Results for competition {competition_id} are incomplete.",
                    stats::setNames(reasons, rep("x", length(reasons)))))
  }
  if (!nrow(dt)) {
    out <- .empty_calendar_results_dt(fetch_ok = fetch_ok)
    if (!fetch_ok) data.table::setattr(out, "fetch_reason", paste(reasons, collapse = "; "))
    data.table::setattr(out, "days", days)
    return(out)
  }

  day_dates <- .wa_results_day_dates(first$view$dayOptions)
  header <- first$view$header %||% list()
  dt[, `:=`(
    competition_id = competition_id,
    comp_name      = .wa_chr(header$name),
    venue          = .wa_chr(header$venue),
    comp_start     = if (length(day_dates)) min(day_dates, na.rm = TRUE) else as.Date(NA),
    comp_end       = if (length(day_dates)) max(day_dates, na.rm = TRUE) else as.Date(NA),
    meet_code      = NA_character_,
    race_date      = unname(day_dates[as.character(day)])
  )]
  if (anyNA(dt$race_date)) {
    cli::cli_warn("{sum(is.na(dt$race_date))} result row{?s} of competition {competition_id} ha{?s/ve} no readable race date.")
  }

  template <- .empty_calendar_results_dt()
  missing_cols <- setdiff(names(template), names(dt))
  if (length(missing_cols)) {
    cli::cli_abort("Internal error: parsed results lack column{?s} {.val {missing_cols}}.")
  }
  data.table::setcolorder(dt, names(template))
  data.table::setattr(dt, "fetch_ok", fetch_ok)
  if (!fetch_ok) data.table::setattr(dt, "fetch_reason", paste(reasons, collapse = "; "))
  data.table::setattr(dt, "days", days)
  dt[]
}

# ---- request layer ---------------------------------------------------------

.wa_results_state <- new.env(parent = emptyenv())

.wa_results_url <- function(competition_id) {
  paste0("https://www.worldathletics.org/en/competitions/calendar-results/results/", competition_id)
}

#' One HTTP exchange with the results page, returning status and body text
#'
#' The single network seam of this adapter, so tests can replace it. A GET
#' when `action_id` is `NULL`, otherwise the POST the page makes.
#' @keywords internal
#' @noRd
.wa_results_http <- function(url, action_id = NULL, body = NULL, max_tries = 4L, throttle = 0.25) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, "citius R package (https://github.com/peteowen1/citius)")
  req <- httr2::req_timeout(req, 60)
  req <- httr2::req_throttle(req, rate = 1 / throttle)
  req <- httr2::req_retry(
    req,
    max_tries = max_tries,
    is_transient = function(resp) httr2::resp_status(resp) %in% c(408, 425, 429, 500, 502, 503, 504)
  )
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  if (!is.null(action_id)) {
    req <- httr2::req_headers(req, Accept = "text/x-component", `next-action` = action_id)
    req <- httr2::req_body_raw(req, body, type = "text/plain;charset=UTF-8")
  }
  resp <- httr2::req_perform(req)
  list(status = httr2::resp_status(resp),
       text = tryCatch(httr2::resp_body_string(resp, encoding = "UTF-8"), error = function(e) ""))
}

#' Find the id of the site function that serves one day of results
#'
#' Reads the results page, then its script files one at a time until one
#' names `getCompetitionResultsView`. Kept for the R session.
#' @keywords internal
#' @noRd
.wa_results_action_id <- function(competition_id, refresh = FALSE) {
  if (!refresh && !is.null(.wa_results_state$action_id)) return(.wa_results_state$action_id)
  .wa_results_state$action_id <- NULL

  url <- .wa_results_url(competition_id)
  page <- .wa_results_http(url)
  if (page$status != 200L) {
    cli::cli_abort("Results page {.url {url}} answered status {page$status}; cannot find the results request.")
  }
  scripts <- unique(regmatches(
    page$text, gregexpr("/en/_next/static/chunks/[A-Za-z0-9_.~-]+\\.js", page$text))[[1]])
  if (!length(scripts)) {
    cli::cli_abort(c(
      "No script files listed at {.url {url}}.",
      i = "The World Athletics site has probably changed shape again."))
  }
  pattern <- "createServerReference\\)\\(\"([0-9a-f]{40,44})\"[^)]{0,200}\"getCompetitionResultsView\""
  # The newest file that held it is tried first on a refresh, as a redeploy
  # usually renames the file anyway and the order costs nothing otherwise.
  for (s in scripts) {
    js <- .wa_results_http(paste0("https://www.worldathletics.org", s))
    if (js$status != 200L) next
    m <- regmatches(js$text, regexec(pattern, js$text))[[1]]
    if (length(m) == 2L) {
      .wa_results_state$action_id <- m[2]
      return(m[2])
    }
  }
  cli::cli_abort(c(
    "Could not find the site function {.val getCompetitionResultsView} in {length(scripts)} script file{?s} of {.url {url}}.",
    i = "The World Athletics site has probably renamed it; results cannot be read until this adapter is updated."))
}

#' Fetch one day of one competition
#'
#' @return A list with `state`: `"ok"` (with `view`), `"empty"` (the site
#'   confirmed there is nothing), or `"failed"` (with `reason`).
#' @keywords internal
#' @noRd
.wa_results_day <- function(competition_id, day) {
  url <- .wa_results_url(competition_id)
  body <- sprintf("[%d,%d]", competition_id, day)
  resp <- NULL
  for (attempt in 1:2) {
    action_id <- .wa_results_action_id(competition_id, refresh = attempt == 2L)
    resp <- .wa_results_http(url, action_id = action_id, body = body)
    # 404 here means the function id is stale (measured: "Server action not
    # found."), never "no results": look the id up again once.
    if (resp$status != 404L) break
  }
  if (resp$status == 404L) {
    return(list(state = "failed", reason = "the site did not recognise the results request (404) even after looking it up again"))
  }
  if (resp$status >= 400L) {
    cli::cli_abort("Results request to {.url {url}} (day {day}) failed with status {resp$status}.")
  }

  lines <- strsplit(resp$text, "\n", fixed = TRUE)[[1]]
  payload <- lines[startsWith(lines, "1:")]
  if (length(payload) != 1L) {
    return(list(state = "failed", reason = "the answer was not in the expected format (a block page or a changed site)"))
  }
  payload <- substring(payload, 3L)
  if (identical(trimws(payload), "null")) return(list(state = "empty"))
  view <- tryCatch(jsonlite::fromJSON(payload, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(view) || is.null(view$groups) || is.null(view$selectedDay)) {
    return(list(state = "failed", reason = "the answer could not be read as a results view"))
  }
  # A competition the site knows but has no results for answers with its
  # header and nothing else (measured 20 Dec 2026 on a meet six days ahead:
  # no days, no groups, selectedDay ""). That is a confirmed empty answer.
  if (!length(view$groups) && !length(view$dayOptions)) return(list(state = "empty"))
  # The prerendered page silently serves day 1 whatever is asked; make sure
  # this answer is for the day that was asked before trusting it.
  if (!identical(as.character(view$selectedDay), as.character(day))) {
    listed <- suppressWarnings(as.integer(vapply(view$dayOptions, function(d) .wa_chr(d$value), character(1))))
    return(list(state = "failed", listed = listed[!is.na(listed)],
                reason = sprintf("asked for day %d, was served day %s", day, as.character(view$selectedDay))))
  }
  list(state = "ok", view = view)
}

# ---- parsing ---------------------------------------------------------------

.wa_chr <- function(x) if (length(x) == 0L) NA_character_ else as.character(x[[1]])

#' Day number -> date, from the page's day list ("30 MAY 2025")
#'
#' Month names are matched by hand: `%b` depends on the machine's language.
#' @keywords internal
#' @noRd
.wa_results_day_dates <- function(day_options) {
  if (!length(day_options)) return(stats::setNames(as.Date(character()), character()))
  months <- c(JAN = 1, FEB = 2, MAR = 3, APR = 4, MAY = 5, JUN = 6,
              JUL = 7, AUG = 8, SEP = 9, OCT = 10, NOV = 11, DEC = 12)
  out <- vapply(day_options, function(d) {
    m <- regmatches(.wa_chr(d$label), regexec("([0-9]{1,2})\\s+([A-Za-z]{3})[A-Za-z]*\\s+([0-9]{4})", .wa_chr(d$label)))[[1]]
    if (length(m) != 4L) return(NA_character_)
    mon <- months[toupper(m[3])]
    if (is.na(mon)) return(NA_character_)
    sprintf("%s-%02d-%02d", m[4], as.integer(mon), as.integer(m[2]))
  }, character(1))
  stats::setNames(as.Date(out), vapply(day_options, function(d) .wa_chr(d$value), character(1)))
}

#' Flatten one day's view (groups -> disciplines -> races -> rows)
#' @keywords internal
#' @noRd
.wa_results_parse_view <- function(view, day) {
  options <- view$disciplineOptions %||% list()
  option_sex <- stats::setNames(
    vapply(options, function(o) .wa_chr(o$genderCode), character(1)),
    vapply(options, function(o) .wa_chr(o$value), character(1)))

  rows <- list()
  for (g in view$groups %||% list()) {
    for (d in g$disciplines %||% list()) {
      disc_id <- .wa_chr(d$id)
      for (race in d$races %||% list()) {
        disc_name <- .wa_chr(race$disciplineName)
        # Sex: the page's own code for this discipline; where the discipline
        # is not in the page's filter list, the "Men's"/"Women's"/"Mixed"
        # the name starts with. Neither -> NA, never a guess.
        sex <- toupper(unname(option_sex[disc_id]))
        if (is.na(sex) || !nzchar(sex)) {
          sex <- if (grepl("^Men's ", disc_name)) "M"
                 else if (grepl("^Women's ", disc_name)) "W"
                 else if (grepl("^Mixed ", disc_name)) "X"
                 else NA_character_
        }
        heat <- .wa_chr(race$heatNumber)
        round_label <- .wa_chr(race$roundLabel)
        unit_wind <- .wa_chr(race$unitWind)
        for (r in race$rows %||% list()) {
          a <- r$athlete %||% list()
          full_name <- .wa_chr(a$name)
          if (is.na(full_name)) {
            parts <- c(.wa_chr(a$firstName), .wa_chr(a$lastName))
            parts <- parts[!is.na(parts) & nzchar(parts)]
            full_name <- if (length(parts)) paste(parts, collapse = " ") else NA_character_
          }
          row_wind <- .wa_chr(r$wind)
          records <- unlist(lapply(r$records %||% list(), function(x) {
            # Served as {"value": "AR"}; anything shaped differently is kept whole.
            if (is.list(x) && identical(names(x), "value")) .wa_chr(x$value)
            else if (is.list(x)) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
            else as.character(x)
          }))
          rows[[length(rows) + 1L]] <- data.table::data.table(
            event_name         = sub("^(Men's|Women's|Mixed) ", "", disc_name),
            event_id           = suppressWarnings(as.integer(disc_id)),
            sex_code           = sex,
            is_relay           = isTRUE(race$context$isRelay),
            round              = if (is.na(heat)) round_label else paste(round_label, heat),
            race_id            = NA_integer_,
            race_number        = NA_integer_,
            athlete_id         = suppressWarnings(as.integer(.wa_chr(a$id))),
            athlete_name       = full_name,
            athlete_iaaf_id    = NA_integer_,
            birthdate          = as_date_safe(.wa_chr(a$ISOBirthDate)),
            nationality        = .wa_chr(a$nationalityCode),
            mark               = .wa_chr(r$result),
            place              = .wa_chr(r$rank),
            points             = .wa_chr(r$combinedPoints),
            wind               = if (!is.na(row_wind)) row_wind else unit_wind,
            records            = if (length(records)) paste(records, collapse = "; ") else NA_character_,
            remark             = NA_character_,
            day                = day,
            group_heading      = .wa_chr(g$heading),
            discipline_name    = disc_name,
            discipline_code    = .wa_chr(d$code),
            round_label        = round_label,
            heat_number        = heat,
            race_ref           = paste0("day-", day, "-", .wa_chr(race$id)),
            wind_scope         = if (!is.na(row_wind)) "athlete" else if (!is.na(unit_wind)) "race" else NA_character_,
            unit_wind          = unit_wind,
            first_name         = .wa_chr(a$firstName),
            last_name          = .wa_chr(a$lastName),
            birth_year         = suppressWarnings(as.integer(.wa_chr(r$birthDate))),
            athlete_url        = .wa_chr(a$url),
            result_numeric     = suppressWarnings(as.numeric(.wa_chr(r$resultNumeric))),
            rank_display_order = suppressWarnings(as.integer(.wa_chr(r$rankDisplayOrder))),
            qualified          = .wa_chr(r$qualified),
            relay_members      = if (length(r$relayMembers)) {
              as.character(jsonlite::toJSON(r$relayMembers, auto_unbox = TRUE, null = "null"))
            } else NA_character_
          )
        }
      }
    }
  }
  data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
}

.empty_calendar_results_dt <- function(fetch_ok = TRUE) {
  out <- data.table::data.table(
    competition_id = integer(), comp_name = character(), venue = character(),
    comp_start = as.Date(character()), comp_end = as.Date(character()),
    meet_code = character(), event_name = character(),
    event_id = integer(), sex_code = character(), is_relay = logical(),
    round = character(), race_id = integer(), race_number = integer(),
    race_date = as.Date(character()), athlete_id = integer(),
    athlete_name = character(), athlete_iaaf_id = integer(),
    birthdate = as.Date(character()), nationality = character(),
    mark = character(), place = character(), points = character(),
    wind = character(), records = character(), remark = character(),
    day = integer(), group_heading = character(), discipline_name = character(),
    discipline_code = character(), round_label = character(),
    heat_number = character(), race_ref = character(), wind_scope = character(),
    unit_wind = character(), first_name = character(), last_name = character(),
    birth_year = integer(), athlete_url = character(),
    result_numeric = numeric(), rank_display_order = integer(),
    qualified = character(), relay_members = character()
  )
  data.table::setattr(out, "fetch_ok", fetch_ok)
  out
}
