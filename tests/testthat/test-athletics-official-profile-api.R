# Offline tests for athletics_athlete_official_profile() against the JSON
# service the rebuilt World Athletics site reads
# (sdp-wa-proxy.worldathletics.org/athlete-profile/{id}). The fixture is the
# basicData and extendedData blocks of one real response, fetched 20 Dec 2026;
# the rest of the response (bests, honours, results) is left out to keep it
# small. The live tests are in test-athletics-calendar.R.

.wa_profile_fixture_text <- function() {
  paste(readLines(
    testthat::test_path("fixtures", "wa_athlete_profile_14679502_trimmed.json"),
    warn = FALSE, encoding = "UTF-8"
  ), collapse = "\n")
}

# A fake service: always answers with `status` and `text`, and records the
# address asked for in `log$url`.
.wa_fake_profile_site <- function(status = 200L, text = .wa_profile_fixture_text(), log = NULL) {
  function(url, ...) {
    if (!is.null(log)) log$url <- c(log$url, url)
    list(status = status, text = text)
  }
}

.wa_profile_with <- function(basic = list(), extended = list()) {
  j <- jsonlite::fromJSON(.wa_profile_fixture_text(), simplifyVector = FALSE)
  j$basicData <- utils::modifyList(j$basicData, basic, keep.null = TRUE)
  j$extendedData <- utils::modifyList(j$extendedData, extended, keep.null = TRUE)
  as.character(jsonlite::toJSON(j, auto_unbox = TRUE, null = "null"))
}

test_that("a known athlete is read into the old columns plus the new ones", {
  log <- new.env()
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(log = log))
  p <- athletics_athlete_official_profile(14679502)

  expect_equal(log$url, "https://sdp-wa-proxy.worldathletics.org/athlete-profile/14679502")
  expect_equal(nrow(p), 1L)
  expect_equal(names(p), names(.empty_official_profile_dt()))
  expect_equal(p$athlete_id, 14679502L)
  expect_equal(p$family_name, "DUPLANTIS")
  expect_equal(p$given_name, "Armand")
  expect_equal(p$country_code, "SWE")
  expect_equal(p$birthdate, as.Date("1999-11-10"))
  expect_equal(p$sex, "M")
  expect_equal(p$birth_date_raw, "1999-11-10")
  expect_equal(p$birth_date_validity, "D")
  expect_equal(p$other_name, "Mondo Gustav")
  expect_true(p$active)
  # The rebuilt source sends neither of these; they stay as empty columns.
  expect_true(is.na(p$country_name))
  expect_true(is.na(p$iaaf_id))
  expect_true(attr(p, "fetch_ok"))
  # Nothing the source sent is thrown away.
  expect_equal(attr(p, "profile")$basicData$nationalityCode, "SWE")
})

test_that("the source's sex codes map to M, W and X, and anything else is NA", {
  for (case in list(c("m", "M"), c("w", "W"), c("x", "X"), c("W", "W"))) {
    local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(
      text = .wa_profile_with(basic = list(genderCode = case[1]))))
    expect_equal(athletics_athlete_official_profile(14679502)$sex, case[2])
  }
  for (odd in list("q", NULL)) {
    local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(
      text = .wa_profile_with(basic = list(genderCode = odd))))
    expect_true(is.na(athletics_athlete_official_profile(14679502)$sex))
  }
})

test_that("an athlete with no known birth date keeps their row with an empty date", {
  # Measured 20 Dec 2026: such a profile sends both date fields as null.
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(
    text = .wa_profile_with(basic = list(ISOBirthDate = NULL, birthDateValidity = NULL))))
  p <- athletics_athlete_official_profile(14679502)
  expect_equal(nrow(p), 1L)
  expect_true(is.na(p$birthdate))
  expect_true(is.na(p$birth_date_raw))
  expect_true(is.na(p$birth_date_validity))
  expect_true(attr(p, "fetch_ok"))
})

test_that("a date not flagged as a full date is kept as text, never as a date", {
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(
    text = .wa_profile_with(basic = list(ISOBirthDate = "1999-01-01", birthDateValidity = "Y"))))
  p <- athletics_athlete_official_profile(14679502)
  expect_true(is.na(p$birthdate))
  expect_equal(p$birth_date_raw, "1999-01-01")
  expect_equal(p$birth_date_validity, "Y")
})

test_that("the service's own not-found answer is a confirmed miss", {
  body <- '{"title":"Not Found","status":404,"detail":"Athlete 1 not found.","instance":"/athlete-profile/1"}'
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(status = 404L, text = body))
  p <- athletics_athlete_official_profile(1)
  expect_equal(nrow(p), 0L)
  expect_equal(names(p), names(.empty_official_profile_dt()))
  expect_true(attr(p, "fetch_ok"))
})

test_that("a 404 without the service's not-found message is unconfirmed", {
  # An empty 404 is what a wrong path returns; a not-found message for a
  # different athlete does not answer the question asked either.
  other <- '{"status":404,"detail":"Athlete 2 not found."}'
  for (body in list("", "<html>Not Found</html>", '{"status":404}', other)) {
    local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(status = 404L, text = body))
    expect_warning(p <- athletics_athlete_official_profile(1), "404")
    expect_equal(nrow(p), 0L)
    expect_false(attr(p, "fetch_ok"))
    expect_match(attr(p, "fetch_reason"), "404")
  }
})

test_that("a success status that is not a profile is unconfirmed", {
  for (body in list("<html><body>Access denied</body></html>", "", '{"extendedData":{}}', "[]")) {
    local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(text = body))
    expect_warning(p <- athletics_athlete_official_profile(14679502), "not an athlete profile")
    expect_equal(nrow(p), 0L)
    expect_false(attr(p, "fetch_ok"))
  }
})

test_that("a profile for a different athlete than the one asked for is unconfirmed", {
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site())
  expect_warning(p <- athletics_athlete_official_profile(14455361), "not 14455361")
  expect_equal(nrow(p), 0L)
  expect_false(attr(p, "fetch_ok"))
})

test_that("an odd id field in the body is unconfirmed, never an R error or a hit", {
  # A key that only starts with "id" is not the id; an empty or repeated id
  # cannot be matched to the athlete asked for.
  bodies <- list(
    '{"basicData":{"idx":14679502}}',
    '{"basicData":{"id":[]}}',
    '{"basicData":{"id":[1,2]}}',
    '{"basicData":{"id":"abc"}}'
  )
  for (body in bodies) {
    local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(text = body))
    p <- suppressWarnings(athletics_athlete_official_profile(14679502))
    expect_equal(nrow(p), 0L)
    expect_false(attr(p, "fetch_ok"))
  }
  # The id sent as text still matches.
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(
    text = .wa_profile_with(basic = list(id = "14679502"))))
  expect_equal(nrow(athletics_athlete_official_profile(14679502)), 1L)
})

test_that("a server error aborts", {
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(status = 500L, text = "oops"))
  expect_error(athletics_athlete_official_profile(14679502), "500")
})

test_that("an id that is not one positive whole number is refused before any request", {
  log <- new.env()
  local_mocked_bindings(.wa_profile_http = .wa_fake_profile_site(log = log))
  for (bad in list("abc", NA, 0, -5, 1.5, c(1, 2), integer(), 1e12, TRUE)) {
    expect_error(athletics_athlete_official_profile(bad), "positive whole number")
  }
  expect_null(log$url)
})
