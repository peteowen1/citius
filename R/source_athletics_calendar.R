#' Fetch one page of World Athletics' public event calendar
#'
#' `athletics_find_competition()` and `harvest_missing_majors.R`'s discovery
#' list are built by KEYWORD SEARCH SWEEPS against the wrapper's `/athletes`
#' route family -- they can only find a competition someone already thought
#' to search a name for, and on 2026-08-30 that method missed two current
#' Diamond League legs (Xiamen, Shanghai) that a manual browser check found
#' by accident. The calendar is a different, better source for discovery
#' specifically (not results): a genuine date-range-queryable list, 42,270
#' competitions as measured 2026-12-20, from 1914 through scheduled future
#' events.
#'
#' **Source (since 2026-12-20):** the JSON endpoint behind the site's calendar
#' page, `www.worldathletics.org/en/api/competitions`. World Athletics rebuilt
#' its site about 2026-12-15; the page this function used to read
#' (`/competition/calendar-results`, data embedded as `__NEXT_DATA__`) no
#' longer carries the data in its HTML, and the daily harvest failed on every
#' run from 16 Dec until this change. Checked against the calendar stored on
#' 2026-09-16: for 500 meets overlapping August 2026 the venue and ranking
#' category are equal on 500, the name and start date on 497, and all 410
#' catalogue meets of that month are returned.
#'
#' What the endpoint does, each measured 2026-12-20:
#' * The window is an OVERLAP test: a meet is returned if it ends on or after
#'   `start_date` and starts on or before `end_date`. So a meet can start
#'   before `start_date` (a 2015 query returns one that began in 2007 and
#'   ended in 2015); post-filter `start_date` for a hard boundary.
#' * `today` anchors the list. Without it the endpoint drops everything that
#'   ended before the real current date, whatever `from` says. This function
#'   always sends `today` equal to `from`.
#' * **A parameter it does not understand is ignored without an error**: a
#'   malformed date returns the upcoming-meets list with HTTP 200. So every
#'   returned row is checked against the requested window, and rows outside
#'   it mark the page `fetch_ok = FALSE`.
#' * Page size is at most 100 (`top`); larger values are cut to 100.
#' * Ordering among meets on the same date did not hold between pages on the
#'   one occasion it was checked (seen once): a meet closed one page and
#'   opened the next, and the total came up one distinct id short. See
#'   [athletics_calendar_all()], which detects and repairs that.
#'
#' Competition `id` values are the SAME id namespace this package's
#' `athletics_competition_results()` takes -- a calendar hit's
#' `competition_id` is usable directly to fetch results.
#'
#' @param start_date,end_date `Date` or `"YYYY-MM-DD"` string, inclusive.
#'   `NULL` for no bound on that side (`start_date = NULL` is sent as
#'   1900-01-01, before the earliest listed meet).
#' @param query Free-text competition name search, as the site's own search
#'   box does, or `NULL`.
#' @param offset Row offset for pagination, in steps of 100. `NULL`/`0` for
#'   the first page.
#' @return A `data.table` with columns `competition_id`, `name`, `venue`,
#'   `area`, `meet_code`, `disciplines`, `competition_group`,
#'   `competition_subgroup`, `start_date`, `has_results`, `has_api_results`,
#'   `has_startlist` (the pre-rebuild columns; `competition_group` lists the
#'   same groups but not always in the old order, 454 of 500 identical; the
#'   endpoint has no subgroup, API-results or startlist field, so those three
#'   are `NA`),
#'   then `end_date`, `area_code`, `country`, `indoor`, `permit_level`,
#'   `has_competition_serie`, `discipline_codes`, `website_url`,
#'   `results_url`, `url`. Not kept: organiser contacts and discipline ids.
#'   Two attributes: `"hits"` gives the total match count for the query (not
#'   just this page), and `"fetch_ok"` distinguishes a CONFIRMED answer
#'   (`TRUE`: a well-formed response, even with zero matches) from one that
#'   could not be confirmed (`FALSE`): a 404, a body without a numeric `count`
#'   or a `documents` list, or rows outside the requested window. Both shapes
#'   can be a zero-row table, so always check `fetch_ok` before trusting a
#'   zero-row result; `"fetch_fail_reason"` says why. See
#'   [athletics_calendar_all()]'s `"complete"` attribute for the paginated
#'   equivalent.
#' @examples
#' \dontrun{
#' athletics_calendar(start_date = "2026-01-01", end_date = "2026-12-31")
#' }
#' @export
athletics_calendar <- function(start_date = NULL, end_date = NULL, query = NULL,
                                offset = NULL) {
  from <- .calendar_date(start_date, "start_date") %||% as.Date("1900-01-01")
  to <- .calendar_date(end_date, "end_date")
  if (!is.null(to) && to < from) {
    cli::cli_abort("{.arg end_date} ({to}) is before {.arg start_date} ({from}).")
  }
  skip <- as.integer(offset %||% 0L)
  if (is.na(skip) || skip < 0L) cli::cli_abort("{.arg offset} must be a whole number, 0 or more.")

  qs <- list(
    today  = format(from, "%Y-%m-%d"),
    from   = format(from, "%Y-%m-%d"),
    to     = if (!is.null(to)) format(to, "%Y-%m-%d"),
    search = if (!is.null(query) && nzchar(trimws(query))) trimws(query),
    top    = "100",
    skip   = as.character(skip)
  )
  qs <- qs[!vapply(qs, is.null, logical(1))]
  url <- paste0(
    "https://www.worldathletics.org/en/api/competitions?",
    paste(names(qs), utils::URLencode(vapply(qs, as.character, character(1)), reserved = TRUE), sep = "=", collapse = "&")
  )

  # citius_get_json() aborts on any other HTTP failure and on a 200 that is
  # not JSON (the WAF/interstitial signature), and returns NULL on a 404. For
  # an API route a 404 means the route moved, as it did on 2026-12-15, so it
  # is NOT a confirmed "no meets".
  j <- citius_get_json(url)
  if (is.null(j)) {
    cli::cli_warn("{.url {url}} returned 404: the calendar endpoint may have moved. Treating as UNCONFIRMED.")
    return(.empty_calendar_dt(fetch_ok = FALSE, reason = "404 from the calendar endpoint"))
  }
  hits <- suppressWarnings(as.integer(j$count %||% NA))
  if (length(hits) != 1L || is.na(hits) || !is.list(j$documents)) {
    cli::cli_warn(c(
      "Calendar response from {.url {url}} has no numeric {.field count} or no {.field documents} list.",
      i = "The response shape changed. Treating as UNCONFIRMED, not a real zero-hit result -- check attr(result, \"fetch_ok\")."
    ))
    return(.empty_calendar_dt(fetch_ok = FALSE, reason = "response without count/documents"))
  }
  if (!length(j$documents)) {
    # A well-formed answer with no rows: nothing matched (hits 0), or the
    # offset is past the end (hits > 0). Either way confirmed.
    out <- .empty_calendar_dt(fetch_ok = TRUE)
    data.table::setattr(out, "hits", hits)
    return(out[])
  }

  lab <- function(x, field) {
    v <- vapply(x %||% list(), function(z) as.character(z[[field]] %||% NA_character_), character(1))
    v <- v[!is.na(v) & nzchar(v)]
    if (length(v)) paste(v, collapse = ", ") else NA_character_
  }
  chr <- function(x) if (length(x) == 0L) NA_character_ else as.character(x[[1]])
  dt <- data.table::rbindlist(lapply(j$documents, function(r) data.table::data.table(
    competition_id        = suppressWarnings(as.integer(r$Id %||% NA_integer_)),
    name                  = chr(r$Name),
    venue                 = chr(r$Venue$DisplayName %||% r$Venue$Name),
    area                  = .calendar_area_name(chr(r$AreaCode)),
    meet_code             = chr(r$RankingCategory$Label),
    disciplines           = lab(r$CompetitionDisciplineCategories, "Label"),
    competition_group     = lab(r$CompetitionGroups, "Name"),
    competition_subgroup  = NA_character_,
    start_date            = as_date_safe(r$ISOStartDate %||% NA),
    has_results           = isTRUE(r$HasResults),
    has_api_results       = NA,
    has_startlist         = NA,
    end_date              = as_date_safe(r$ISOEndDate %||% NA),
    area_code             = chr(r$AreaCode),
    country               = chr(r$Venue$CountryCode),
    indoor                = if (is.null(r$Venue$Indoor)) NA else identical(tolower(as.character(r$Venue$Indoor)), "true"),
    permit_level          = chr(r$PermitLevel$Label),
    has_competition_serie = isTRUE(r$HasCompetitionSerie),
    discipline_codes      = {
      v <- vapply(r$Disciplines %||% list(), function(z) paste0(z$Code %||% "", "/", z$GenderCode %||% ""), character(1))
      if (length(v)) paste(v, collapse = ", ") else NA_character_
    },
    website_url           = chr(r$WebsiteUrl),
    results_url           = chr(r$ResultsUrl),
    url                   = chr(r$Url)
  )), use.names = TRUE, fill = TRUE)

  # The endpoint ignores a parameter it cannot read and answers with the
  # upcoming list instead. Rows that do not overlap the requested window are
  # the only sign of that, so they make the page unconfirmed.
  outside <- (!is.na(dt$end_date) & dt$end_date < from) |
    (!is.null(to) & !is.na(dt$start_date) & dt$start_date > (to %||% as.Date(NA)))
  outside[is.na(outside)] <- FALSE
  data.table::setattr(dt, "hits", hits)
  if (any(outside)) {
    cli::cli_warn(c(
      "{sum(outside)} of {nrow(dt)} calendar row{?s} fall outside the requested window {from} .. {to %||% 'open'}.",
      i = "The endpoint ignores parameters it does not understand. Treating the page as UNCONFIRMED."
    ))
    data.table::setattr(dt, "fetch_ok", FALSE)
    data.table::setattr(dt, "fetch_fail_reason", "rows outside the requested window")
    return(dt[])
  }
  data.table::setattr(dt, "fetch_ok", TRUE)
  dt[]
}

.calendar_date <- function(x, arg) {
  if (is.null(x)) return(NULL)
  d <- if (inherits(x, "Date")) x else suppressWarnings(as.Date(as.character(x), format = "%Y-%m-%d"))
  if (length(d) != 1L || is.na(d)) cli::cli_abort("{.arg {arg}} must be one Date or a {.val YYYY-MM-DD} string.")
  d
}

# The pre-rebuild page gave the area by name; the endpoint gives a code. The
# six pairs were read off 500 meets held in both (2026-12-20), one name per
# code. An unknown code is passed through, never turned into NA.
.calendar_area_name <- function(code) {
  map <- c(AFR = "Africa", ASI = "Asia", EUR = "Europe",
           NAM = "North and Central America", OCE = "Oceania", SAM = "South America")
  out <- unname(map[code])
  ifelse(is.na(out), code, out)
}

.empty_calendar_dt <- function(fetch_ok = TRUE, reason = NA_character_) {
  out <- data.table::data.table(
    competition_id = integer(), name = character(), venue = character(),
    area = character(), meet_code = character(), disciplines = character(),
    competition_group = character(), competition_subgroup = character(),
    start_date = as.Date(character()), has_results = logical(),
    has_api_results = logical(), has_startlist = logical(),
    end_date = as.Date(character()), area_code = character(), country = character(),
    indoor = logical(), permit_level = character(), has_competition_serie = logical(),
    discipline_codes = character(), website_url = character(),
    results_url = character(), url = character()
  )
  data.table::setattr(out, "hits", 0L)
  data.table::setattr(out, "fetch_ok", fetch_ok)
  if (!fetch_ok) data.table::setattr(out, "fetch_fail_reason", reason)
  out
}

#' Fetch the FULL World Athletics calendar for a query, paging automatically
#'
#' Loops [athletics_calendar()] over `offset` (steps of 100, the endpoint's
#' fixed page size) until every matching row has been fetched. For the
#' unfiltered world query that is ~423 requests (42,270 hits / 100) --
#' expect this to take real time, and narrow with `start_date`/`end_date`
#' when you don't actually need the whole history in one call.
#'
#' @inheritParams athletics_calendar
#' @param max_pages Safety cap on the number of pages fetched, in case
#'   `hits` is corrupt or the loop otherwise fails to terminate. Defaults to
#'   500 (50,000 rows), comfortably above the 2026-08-30 measured total.
#' @param throttle Seconds to sleep between page requests, additional to
#'   [citius_get_json()]'s own per-host throttle -- this is a real public
#'   website, not a bulk data endpoint, and pulling ~400 pages back-to-back
#'   with no pacing is not a reasonable way to use it.
#' @return A single combined `data.table`, same columns as
#'   [athletics_calendar()]. Attribute `"hits"` gives the total the server
#'   reported. Attribute `"complete"` is `TRUE` only if every page fetched
#'   cleanly (`fetch_ok`) AND the final row count matches `hits` (after
#'   dropping unresolvable-id rows, see below) -- **always check this before
#'   trusting the result is the whole calendar**, since a page can fail
#'   mid-run (a transient block, a WAF interstitial) without raising an
#'   error, per [athletics_calendar()]'s `fetch_ok`. On `FALSE`, attribute
#'   `"failed_offsets"` lists which page offsets did not fetch cleanly, and
#'   `"dropped_bad_id"` gives how many rows were dropped for having no
#'   parseable `competition_id` (found in review 2026-08-30: these used to
#'   be silently merged into one `NA`-keyed group by the de-duplication
#'   step, discarding every other genuinely distinct competition an
#'   unparseable id happened to share `NA` with). Attribute
#'   `"refetched_windows"` counts the date sub-windows fetched again to
#'   repair a page-boundary skip: a meet can be served on two neighbouring
#'   pages while another is never served (seen once, 2026-12-20). When the distinct
#'   ids fall short of `hits` with every page clean, the window is halved and
#'   each half fetched again until the gap closes; that needs both dates.
#' @examples
#' \dontrun{
#' athletics_calendar_all(start_date = "2026-01-01", end_date = "2026-12-31")
#' }
#' @export
athletics_calendar_all <- function(start_date = NULL, end_date = NULL, query = NULL,
                                    max_pages = 500L, throttle = 1) {
  first <- athletics_calendar(start_date, end_date, query, offset = 0L)
  hits <- attr(first, "hits") %||% 0L
  failed_offsets <- integer()
  if (!isTRUE(attr(first, "fetch_ok"))) failed_offsets <- c(failed_offsets, 0L)
  if (!nrow(first)) {
    data.table::setattr(first, "complete", isTRUE(attr(first, "fetch_ok")) && hits == 0L)
    data.table::setattr(first, "failed_offsets", failed_offsets)
    data.table::setattr(first, "dropped_bad_id", 0L)
    data.table::setattr(first, "refetched_windows", 0L)
    return(first)
  }
  # An unconfirmed first page means the query itself was not understood (or
  # the endpoint moved). Every later page would be the same wrong answer, so
  # stop here rather than send dozens more requests for it.
  if (length(failed_offsets)) {
    data.table::setattr(first, "complete", FALSE)
    data.table::setattr(first, "failed_offsets", failed_offsets)
    data.table::setattr(first, "dropped_bad_id", sum(is.na(first$competition_id)))
    data.table::setattr(first, "refetched_windows", 0L)
    cli::cli_warn("The first calendar page was not confirmed ({attr(first, 'fetch_fail_reason') %||% 'unknown reason'}); not paging further. Result is INCOMPLETE.")
    return(first)
  }

  pages <- list(first)
  n_pages <- ceiling(hits / 100)
  capped <- n_pages > max_pages
  if (capped) {
    cli::cli_warn("{n_pages} pages needed for {hits} hits, capped at {max_pages} ({max_pages * 100} rows).")
    n_pages <- max_pages
  }
  if (n_pages > 1) {
    for (p in seq_len(n_pages - 1)) {
      Sys.sleep(throttle)
      offset <- p * 100L
      # A page fetch can throw (citius_get_json() aborts loudly on a
      # persistent non-404 HTTP failure) -- correct in isolation, but inside
      # a ~400-iteration loop an uncaught error unwinds the stack and
      # discards every page already fetched. Catch it, keep what's already
      # in hand, mark the run incomplete, and stop rather than losing
      # everything. Found in review 2026-08-30.
      pg <- tryCatch(
        athletics_calendar(start_date, end_date, query, offset = offset),
        error = function(e) {
          cli::cli_warn("Page at offset {offset} failed: {conditionMessage(e)}. Stopping pagination with {length(pages)} of {n_pages} pages -- result is INCOMPLETE.")
          NULL
        }
      )
      if (is.null(pg)) { failed_offsets <- c(failed_offsets, offset); break }
      if (!isTRUE(attr(pg, "fetch_ok"))) failed_offsets <- c(failed_offsets, offset)
      pages[[length(pages) + 1]] <- pg
    }
  }

  out <- data.table::rbindlist(pages, use.names = TRUE, fill = TRUE)
  n_bad_id <- sum(is.na(out$competition_id))
  if (n_bad_id) {
    cli::cli_warn("{n_bad_id} row{?s} had no parseable competition_id and {?was/were} dropped, not merged into one group.")
    out <- out[!is.na(competition_id)]
  }
  out <- unique(out, by = "competition_id")

  # PAGE-BOUNDARY REPAIR. The endpoint's order among meets on the same date is
  # not stable between requests, so one meet can close a page and open the
  # next while another is never served (measured 2026-12-20: 27 Nov to 20 Dec,
  # 428 hits, 428 rows, 427 distinct ids). Every page fetched cleanly, yet a
  # meet is missing. Halving the date window and fetching each half again
  # shrinks the pages until the short one fits a single request, where there
  # is no boundary to fall across. Only possible with both dates given.
  refetched <- 0L
  short <- nrow(out) + n_bad_id < hits
  if (short && !length(failed_offsets) && !capped &&
      !is.null(start_date) && !is.null(end_date)) {
    from <- .calendar_date(start_date, "start_date")
    to <- .calendar_date(end_date, "end_date")
    if (to > from) {
      mid <- from + as.integer(floor(as.numeric(to - from) / 2))
      for (w in list(c(from, mid), c(mid + 1L, to))) {
        Sys.sleep(throttle)
        half <- tryCatch(
          athletics_calendar_all(w[1], w[2], query, max_pages = max_pages, throttle = throttle),
          error = function(e) {
            cli::cli_warn("Refetch of {w[1]} .. {w[2]} failed: {conditionMessage(e)}.")
            NULL
          }
        )
        refetched <- refetched + 1L + (attr(half, "refetched_windows") %||% 0L)
        if (is.null(half) || !isTRUE(attr(half, "complete"))) {
          failed_offsets <- c(failed_offsets, NA_integer_)
          next
        }
        out <- unique(data.table::rbindlist(list(out, half), use.names = TRUE, fill = TRUE), by = "competition_id")
      }
    }
  }

  complete <- length(failed_offsets) == 0L && nrow(out) + n_bad_id >= hits
  if (!complete) {
    cli::cli_warn(c(
      "Fetched {nrow(out)} distinct competitions but the server reported {hits} hits.",
      i = "{length(failed_offsets)} page{?s} or window{?s} did not fetch cleanly (offsets: {paste(failed_offsets, collapse=', ')}). Result is INCOMPLETE -- check attr(result, \"failed_offsets\") before treating this as the full calendar."
    ))
  }
  data.table::setattr(out, "hits", hits)
  data.table::setattr(out, "complete", complete)
  data.table::setattr(out, "failed_offsets", failed_offsets)
  data.table::setattr(out, "dropped_bad_id", n_bad_id)
  data.table::setattr(out, "refetched_windows", refetched)
  out[]
}
