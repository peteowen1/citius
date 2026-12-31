# Offline tests for athletics_calendar() / athletics_calendar_all() against the
# JSON endpoint World Athletics moved to about 2026-12-15. The fixture is 427
# real meets returned for 2026-11-27 .. 2026-12-20 (fetched 2026-12-20), with
# organiser contacts removed and each discipline list cut to two entries. The
# fake server below copies what the endpoint was measured to do: an overlap
# window, pages of at most 100, a total in `count`, and no error for a
# parameter it cannot read.

.wa_fixture <- function() {
  jsonlite::fromJSON(
    testthat::test_path("fixtures", "wa_calendar_2026-11-27_2026-12-20.json"),
    simplifyVector = FALSE
  )
}

.wa_query <- function(url) {
  kv <- strsplit(strsplit(sub("^[^?]*\\?", "", url), "&", fixed = TRUE)[[1]], "=", fixed = TRUE)
  stats::setNames(lapply(kv, function(x) utils::URLdecode(x[2])), vapply(kv, `[`, "", 1))
}

# `unstable_at`: a skip value at which the full-window page is served from an
# order with two neighbouring meets swapped, which is how the live endpoint
# repeated one meet across a page boundary and never served another.
.wa_fake_server <- function(docs, unstable_at = NULL, full = c("2026-11-27", "2026-12-20"), log = NULL) {
  function(url, ...) {
    q <- .wa_query(url)
    if (!is.null(log)) log$urls <- c(log$urls, url)
    start <- vapply(docs, function(d) d$ISOStartDate, "")
    end <- vapply(docs, function(d) d$ISOEndDate, "")
    keep <- end >= q$from
    if (!is.null(q$to)) keep <- keep & start <= q$to
    if (!is.null(q$search)) keep <- keep & grepl(q$search, vapply(docs, function(d) d$Name, ""), fixed = TRUE)
    hit <- docs[keep][order(start[keep])]
    skip <- as.integer(q$skip)
    if (!is.null(unstable_at) && skip == unstable_at && identical(c(q$from, q$to), full) && length(hit) > skip + 1L) {
      hit[c(skip, skip + 1L)] <- hit[c(skip + 1L, skip)]
    }
    idx <- seq_len(length(hit))
    idx <- idx[idx > skip & idx <= skip + 100L]
    list(count = length(hit), documents = hit[idx])
  }
}

test_that("one calendar page parses to the pre-rebuild columns plus the new ones", {
  docs <- .wa_fixture()
  local_mocked_bindings(citius_get_json = .wa_fake_server(docs))
  cal <- athletics_calendar("2026-11-27", "2026-12-20")
  expect_equal(nrow(cal), 100L)
  expect_equal(attr(cal, "hits"), 427L)
  expect_true(attr(cal, "fetch_ok"))
  old <- c("competition_id", "name", "venue", "area", "meet_code", "disciplines",
           "competition_group", "competition_subgroup", "start_date", "has_results",
           "has_api_results", "has_startlist")
  expect_identical(names(cal)[seq_along(old)], old)
  expect_true(all(c("end_date", "area_code", "country", "indoor", "permit_level", "url") %in% names(cal)))
  expect_type(cal$competition_id, "integer")
  expect_s3_class(cal$start_date, "Date")
  # Coverage, not presence: a column that parses to all-NA is a broken parse.
  for (k in c("competition_id", "name", "venue", "area", "meet_code", "start_date", "end_date", "country")) {
    expect_false(anyNA(cal[[k]]), info = k)
  }
  expect_true(all(cal$area %in% c("Africa", "Asia", "Europe", "North and Central America", "Oceania", "South America")))
  expect_true(any(cal$has_results) && !all(cal$has_results))
  # The endpoint has no such fields; NA says so, FALSE would claim knowledge.
  expect_true(all(is.na(cal$has_api_results)) && all(is.na(cal$has_startlist)))
})

test_that("the request always anchors `today` to the start date", {
  log <- new.env()
  local_mocked_bindings(citius_get_json = .wa_fake_server(.wa_fixture(), log = log))
  athletics_calendar("2026-11-27", "2026-12-20", offset = 100L)
  q <- .wa_query(log$urls[1])
  expect_match(log$urls[1], "^https://www\\.worldathletics\\.org/en/api/competitions\\?")
  expect_identical(q$today, "2026-11-27")
  expect_identical(q$from, "2026-11-27")
  expect_identical(q$to, "2026-12-20")
  expect_identical(q$top, "100")
  expect_identical(q$skip, "100")
})

test_that("a confirmed empty answer is fetch_ok, an unconfirmed one is not", {
  docs <- .wa_fixture()
  local_mocked_bindings(citius_get_json = .wa_fake_server(docs))
  none <- athletics_calendar("2026-11-27", "2026-12-20", query = "zzzznonexistentcompetitionxyz123")
  expect_equal(nrow(none), 0L)
  expect_true(attr(none, "fetch_ok"))
  expect_equal(attr(none, "hits"), 0L)

  local_mocked_bindings(citius_get_json = function(url, ...) NULL)
  expect_warning(gone <- athletics_calendar("2026-11-27", "2026-12-20"), "404")
  expect_equal(nrow(gone), 0L)
  expect_false(attr(gone, "fetch_ok"))

  local_mocked_bindings(citius_get_json = function(url, ...) list(props = list()))
  expect_warning(odd <- athletics_calendar("2026-11-27", "2026-12-20"), "count")
  expect_false(attr(odd, "fetch_ok"))
})

test_that("rows outside the requested window make the page unconfirmed", {
  # What the live endpoint does with a parameter it cannot read: HTTP 200 and
  # the upcoming list, whatever was asked for.
  docs <- .wa_fixture()
  local_mocked_bindings(citius_get_json = function(url, ...) list(count = length(docs), documents = docs[1:100]))
  expect_warning(cal <- athletics_calendar("2015-01-01", "2015-12-31"), "outside the requested window")
  expect_false(attr(cal, "fetch_ok"))
  all <- suppressWarnings(athletics_calendar_all("2015-01-01", "2015-12-31", throttle = 0))
  expect_false(attr(all, "complete"))
})

test_that("bad dates stop before any request is made", {
  local_mocked_bindings(citius_get_json = function(url, ...) stop("no request expected"))
  expect_error(athletics_calendar(start_date = "notadate"), "start_date")
  expect_error(athletics_calendar("2026-12-20", "2026-11-27"), "before")
})

test_that("athletics_calendar_all() pages to the end and reports itself complete", {
  docs <- .wa_fixture()
  local_mocked_bindings(citius_get_json = .wa_fake_server(docs))
  cal <- athletics_calendar_all("2026-11-27", "2026-12-20", throttle = 0)
  expect_equal(nrow(cal), 427L)
  expect_equal(attr(cal, "hits"), 427L)
  expect_false(anyDuplicated(cal$competition_id) > 0)
  expect_true(attr(cal, "complete"))
  expect_length(attr(cal, "failed_offsets"), 0)
  expect_equal(attr(cal, "refetched_windows"), 0L)
})

test_that("a meet skipped at a page boundary is recovered by refetching halves", {
  docs <- .wa_fixture()
  ids <- as.integer(vapply(docs, function(d) d$Id, ""))
  local_mocked_bindings(citius_get_json = .wa_fake_server(docs, unstable_at = 200L))

  # The fault itself, as measured live: every page is clean, one id is missing.
  pages <- lapply(c(0L, 100L, 200L, 300L, 400L), function(o) athletics_calendar("2026-11-27", "2026-12-20", offset = o))
  raw <- data.table::rbindlist(pages)
  expect_equal(nrow(raw), 427L)
  expect_equal(data.table::uniqueN(raw$competition_id), 426L)

  cal <- athletics_calendar_all("2026-11-27", "2026-12-20", throttle = 0)
  expect_setequal(cal$competition_id, ids)
  expect_true(attr(cal, "complete"))
  expect_gt(attr(cal, "refetched_windows"), 0L)
})

test_that("a shortfall that cannot be repaired is reported incomplete, not passed", {
  docs <- .wa_fixture()
  short <- .wa_fake_server(docs)
  # The server claims one more meet than it will ever serve.
  local_mocked_bindings(citius_get_json = function(url, ...) { r <- short(url); r$count <- r$count + 1L; r })
  expect_warning(cal <- athletics_calendar_all("2026-12-01", "2026-12-01", throttle = 0), "INCOMPLETE")
  expect_false(attr(cal, "complete"))
})

test_that("max_pages stays a cap: a capped fetch is incomplete and is not refetched", {
  docs <- .wa_fixture()
  log <- new.env()
  local_mocked_bindings(citius_get_json = .wa_fake_server(docs, log = log))
  out <- suppressWarnings(
    athletics_calendar_all("2026-11-27", "2026-12-20", max_pages = 1L, throttle = 0)
  )
  expect_equal(nrow(out), 100L)
  expect_false(attr(out, "complete"))
  expect_equal(attr(out, "refetched_windows") %||% 0L, 0L)
})

test_that("an empty-list field keeps its row and reads as NA", {
  docs <- .wa_fixture()[1:2]
  docs[[1]]$Name <- list()
  local_mocked_bindings(citius_get_json = function(url, ...) list(count = 2L, documents = docs))
  out <- athletics_calendar("2026-11-27", "2026-12-20")
  expect_equal(nrow(out), 2L)
  expect_true(is.na(out$name[1]))
})
