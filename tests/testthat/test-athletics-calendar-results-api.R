# Offline tests for athletics_calendar_results() against the World Athletics
# site as rebuilt about 15 Dec 2026. The fixture is real data: days 1 and 2 of
# the 2025 World Championships (7190593), cut to a few races of three rows and
# with the page's day list cut to those two days.
#
# `.wa_results_http()` is the adapter's only network call, so a fake of it
# stands in for the site: the results page, its script files, and the POST
# that serves one day.

.wa_results_fixture <- function() {
  jsonlite::fromJSON(
    testthat::test_path("fixtures", "wa_results_7190593_days1-2_trimmed.json"),
    simplifyVector = FALSE
  )
}

# `live_id`: the function id the fake site accepts. `answer`: day -> body text
# of the "1:" line, overriding the fixture. `named`: whether any script file
# names getCompetitionResultsView. `log`: environment collecting requests.
.wa_fake_results_site <- function(views = .wa_results_fixture(), live_id = strrep("a", 42),
                                  answer = list(), named = TRUE, log = NULL) {
  function(url, action_id = NULL, body = NULL, ...) {
    kind <- if (!is.null(action_id)) "post" else if (grepl("\\.js$", url)) "script" else "page"
    if (!is.null(log)) log$calls <- c(log$calls, kind)
    if (kind == "page") {
      return(list(status = 200L, text = paste0(
        '<script src="/en/_next/static/chunks/one.js"></script>',
        '<script src="/en/_next/static/chunks/two.js"></script>')))
    }
    if (kind == "script") {
      holds <- named && grepl("two\\.js$", url)
      return(list(status = 200L, text = if (holds) {
        sprintf('let V=(0,O.createServerReference)("%s",O.callServer,void 0,O.findSourceMapURL,"getCompetitionResultsView");', live_id)
      } else 'let W=(0,O.createServerReference)("40ffffffffffffffffffffffffffffffffffffffff",O.callServer,void 0,O.findSourceMapURL,"somethingElse");'))
    }
    if (!identical(action_id, live_id)) return(list(status = 404L, text = "Server action not found."))
    day <- as.character(jsonlite::fromJSON(body)[2])
    payload <- answer[[day]] %||% if (is.null(views[[day]])) "null" else {
      as.character(jsonlite::toJSON(views[[day]], auto_unbox = TRUE, null = "null"))
    }
    list(status = 200L, text = paste0('0:{"a":"$@1","f":"","q":"","i":false,"b":"2.1.0"}\n1:', payload, "\n"))
  }
}

.wa_reset_action_id <- function(value = NULL) {
  .wa_results_state$action_id <- value
  withr::defer(.wa_results_state$action_id <- NULL, envir = parent.frame())
}

test_that("a two-day meet is read day by day into the old columns plus the new ones", {
  .wa_reset_action_id()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site())
  r <- athletics_calendar_results(7190593, throttle = 0)

  expect_true(attr(r, "fetch_ok"))
  expect_equal(attr(r, "days"), 1:2)
  expect_equal(names(r), names(.empty_calendar_results_dt()))
  expect_equal(r[, .N, by = day]$N, c(11L, 6L))
  expect_equal(unique(r$competition_id), 7190593L)
  expect_equal(unique(r$comp_name), "World Athletics Championships Tokyo 2025")
  expect_equal(unique(r$comp_start), as.Date("2025-09-13"))
  expect_equal(unique(r$comp_end), as.Date("2025-09-14"))
  expect_equal(sort(unique(r$race_date)), as.Date(c("2025-09-13", "2025-09-14")))

  # Coverage, not presence: every row has the fields the mapper needs.
  for (col in c("event_name", "event_id", "sex_code", "round", "athlete_name", "mark", "race_ref")) {
    expect_false(anyNA(r[[col]]), info = col)
  }
  expect_false(anyNA(r[is_relay == FALSE]$athlete_id))
  expect_false(anyNA(r[is_relay == FALSE]$birthdate))

  # Track wind is one reading per race; jump wind is per athlete.
  sprint <- r[event_name == "100 Metres" & round == "ROUND 1 - HEAT 1"]
  expect_equal(unique(sprint$wind), "+0.3")
  expect_equal(unique(sprint$wind_scope), "race")
  jump <- r[event_name == "Long Jump" & day == 1L]
  expect_equal(jump$wind, c("+0.8", "+1.7", "+0.3"))
  expect_equal(unique(jump$wind_scope), "athlete")

  relay <- r[is_relay == TRUE]
  expect_equal(nrow(relay), 2L)
  expect_equal(unique(relay$sex_code), "X")
  expect_true(all(is.na(relay$athlete_id)))
  expect_equal(relay$mark[1], "3:08.80")
  expect_setequal(r[!is.na(qualified)]$qualified, c("Q", "q"))
})

test_that("sex falls back to the discipline name when the page's filter list lacks it", {
  .wa_reset_action_id()
  views <- .wa_results_fixture()
  for (d in names(views)) views[[d]]$disciplineOptions <- list()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(views))
  r <- athletics_calendar_results(7190593, throttle = 0)
  expect_equal(r[, .N, keyby = sex_code]$N, c(9L, 6L, 2L))   # M, W, X
  expect_equal(r[, .N, keyby = sex_code]$sex_code, c("M", "W", "X"))
})

test_that("the mapper accepts the new shape and keeps every race apart", {
  .wa_reset_action_id()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site())
  r <- athletics_calendar_results(7190593, throttle = 0)
  m <- map_calendar_results_to_championship_schema(r)
  expect_equal(nrow(m), 15L)                       # 17 rows less 2 relay rows
  expect_false(anyNA(m$event_id))
  expect_false(anyNA(m$perf))
  expect_equal(data.table::uniqueN(m$race_key), 5L)
  expect_equal(m[, .N, by = race_key]$N, rep(3L, 5))
})

test_that("a confirmed empty answer is zero rows with fetch_ok TRUE", {
  .wa_reset_action_id()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(views = list()))
  r <- athletics_calendar_results(1)
  expect_equal(nrow(r), 0L)
  expect_true(attr(r, "fetch_ok"))

  # A meet the site knows but has no results for: header only, no days.
  header_only <- '{"header":{"name":"X","dateLine":"SAT, 26 DEC 2026","venue":"Y"},"dayOptions":[],"selectedDay":"","disciplineOptions":[],"groups":[]}'
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(answer = list(`1` = header_only)))
  r <- athletics_calendar_results(7247888)
  expect_equal(nrow(r), 0L)
  expect_true(attr(r, "fetch_ok"))
})

test_that("a stale function id is looked up again once, then the read succeeds", {
  .wa_reset_action_id(strrep("b", 42))            # id from before a redeploy
  log <- new.env()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(log = log))
  r <- athletics_calendar_results(7190593, throttle = 0)
  expect_true(attr(r, "fetch_ok"))
  expect_equal(nrow(r), 17L)
  expect_equal(sum(log$calls == "page"), 1L)      # one lookup, not one per day
  expect_equal(.wa_results_state$action_id, strrep("a", 42))
})

test_that("a request the site keeps rejecting is unconfirmed, never an empty success", {
  .wa_reset_action_id()
  site <- .wa_fake_results_site()
  local_mocked_bindings(.wa_results_http = function(url, action_id = NULL, body = NULL, ...) {
    if (!is.null(action_id)) return(list(status = 404L, text = "Server action not found."))
    site(url)
  })
  expect_warning(r <- athletics_calendar_results(7190593, throttle = 0), "could not be read")
  expect_equal(nrow(r), 0L)
  expect_false(attr(r, "fetch_ok"))
  expect_match(attr(r, "fetch_reason"), "404")
})

test_that("a site that no longer names the function aborts instead of reporting no results", {
  .wa_reset_action_id()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(named = FALSE))
  expect_error(athletics_calendar_results(7190593), "getCompetitionResultsView")
})

test_that("a day answered with another day's view marks the result incomplete", {
  .wa_reset_action_id()
  views <- .wa_results_fixture()
  day1 <- as.character(jsonlite::toJSON(views[["1"]], auto_unbox = TRUE, null = "null"))
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(answer = list(`2` = day1)))
  expect_warning(r <- athletics_calendar_results(7190593, throttle = 0), "incomplete")
  expect_false(attr(r, "fetch_ok"))
  expect_match(attr(r, "fetch_reason"), "asked for day 2, was served day 1")
  expect_equal(unique(r$day), 1L)                 # day 1 kept, not doubled
  expect_equal(nrow(r), 11L)
})

test_that("a listed day served empty, and a block page, are both unconfirmed", {
  .wa_reset_action_id()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(answer = list(`2` = "null")))
  expect_warning(r <- athletics_calendar_results(7190593, throttle = 0), "incomplete")
  expect_false(attr(r, "fetch_ok"))
  expect_equal(nrow(r), 11L)

  site <- .wa_fake_results_site()
  local_mocked_bindings(.wa_results_http = function(url, action_id = NULL, body = NULL, ...) {
    if (!is.null(action_id)) return(list(status = 200L, text = "<html><body>Access denied</body></html>"))
    site(url)
  })
  expect_warning(r <- athletics_calendar_results(7190593, throttle = 0), "could not be read")
  expect_false(attr(r, "fetch_ok"))
})

test_that("a competition id that is not one positive whole number stops before any request", {
  local_mocked_bindings(.wa_results_http = function(...) stop("no request expected"))
  expect_error(athletics_calendar_results("abc"), "positive whole number")
  expect_error(athletics_calendar_results(c(1, 2)), "positive whole number")
  expect_error(athletics_calendar_results(-5), "positive whole number")
})

test_that("two races of one event with the same round label stay two races in the mapper", {
  # race_id and race_number are no longer served, so only race_ref tells
  # these apart. Before the mapper used it, both races shared one key and
  # every row was dropped as contradictory.
  .wa_reset_action_id()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site())
  r <- athletics_calendar_results(7190593, throttle = 0)
  heats <- r[event_name == "100 Metres" & day == 1L]
  heats[, round := "ROUND 1"]                      # same label, two races
  heats[, athlete_id := rep(athlete_id[1:3], 2)]   # same athletes in both
  expect_equal(data.table::uniqueN(heats$race_ref), 2L)
  m <- map_calendar_results_to_championship_schema(heats)
  expect_equal(nrow(m), 6L)
  expect_equal(data.table::uniqueN(m$race_key), 2L)
})

test_that("a listed day served with no races marks the result incomplete", {
  .wa_reset_action_id()
  views <- .wa_results_fixture()
  views[["2"]]$groups <- list()
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(views))
  expect_warning(r <- athletics_calendar_results(7190593, throttle = 0), "incomplete")
  expect_false(attr(r, "fetch_ok"))
  expect_match(attr(r, "fetch_reason"), "day 2: listed by the page but served with no races")
  expect_equal(nrow(r), 11L)
})

test_that("a day label that is not a day number marks the result incomplete", {
  .wa_reset_action_id()
  views <- .wa_results_fixture()
  views[["1"]]$dayOptions[[2]]$value <- "two"
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(views))
  expect_warning(r <- athletics_calendar_results(7190593, throttle = 0), "incomplete")
  expect_false(attr(r, "fetch_ok"))
  expect_match(attr(r, "fetch_reason"), "could not be read as day numbers")
})

test_that("a server error on the results request aborts, it is not read as empty", {
  .wa_reset_action_id()
  site <- .wa_fake_results_site()
  local_mocked_bindings(.wa_results_http = function(url, action_id = NULL, body = NULL, ...) {
    if (!is.null(action_id)) return(list(status = 500L, text = "Internal Server Error"))
    site(url)
  })
  expect_error(athletics_calendar_results(7190593), "status 500")
})

test_that("a meet that lists only later days is read from the first listed day", {
  # Competition 7248910 (22 Dec 2026): the page lists day 2 alone, and a request
  # for day 1 is answered with an empty view of day 2.
  .wa_reset_action_id()
  views <- .wa_results_fixture()
  only2 <- Filter(function(d) identical(as.character(d$value), "2"), views[["2"]]$dayOptions)
  views[["2"]]$dayOptions <- only2
  asked1 <- views[["2"]]
  asked1$groups <- list()
  answer1 <- as.character(jsonlite::toJSON(asked1, auto_unbox = TRUE, null = "null"))
  local_mocked_bindings(.wa_results_http = .wa_fake_results_site(views, answer = list(`1` = answer1)))
  expect_no_warning(r <- athletics_calendar_results(7248910, throttle = 0))
  expect_true(attr(r, "fetch_ok"))
  expect_equal(attr(r, "days"), 2L)
  expect_equal(unique(r$day), 2L)
  expect_equal(nrow(r), 6L)
  expect_equal(unique(r$race_date), as.Date("2025-09-14"))
})
