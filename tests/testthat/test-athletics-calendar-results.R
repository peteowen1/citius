# Live checks against worldathletics.org. The offline tests, with a fake of
# the site, are in test-athletics-calendar-results-api.R.

test_that("athletics_calendar_results() returns real results for a known competition", {
  skip_if_offline("worldathletics.org")
  r <- athletics_calendar_results(7214476)  # 7th Irena Szewinska Memorial
  expect_true(nrow(r) > 0)
  expect_true(attr(r, "fetch_ok"))
  expect_true(all(c("competition_id", "comp_name", "event_name", "athlete_id",
                     "athlete_name", "mark", "place") %in% names(r)))
  expect_equal(unique(r$competition_id), 7214476L)
  # At least one gold-medal-shaped row should have a real mark and a
  # resolvable athlete_id, not just NAs throughout.
  expect_true(any(!is.na(r$mark)))
  expect_true(any(!is.na(r$athlete_id)))
})

test_that("athletics_calendar_results() resolves a competition the community wrapper cannot", {
  skip_if_offline("worldathletics.org")
  # 7147603 is one of 11 competitions confirmed 2026-08-30 to consistently
  # fail with HTTP 500 from worldathletics.nimarion.de, verified NOT stale
  # (World Athletics' own site resolves it at this same id with
  # hasResults = TRUE). This endpoint is a different first-party surface
  # and resolves it cleanly -- the actual proof this function solves the
  # problem it was built for, not just a happy-path smoke test.
  r <- athletics_calendar_results(7147603)
  expect_true(nrow(r) > 0)
  expect_true(attr(r, "fetch_ok"))
})

test_that("athletics_calendar_results() reports a competition that does not exist as confirmed empty", {
  skip_if_offline("worldathletics.org")
  # Before the site was rebuilt (about 15 Dec 2026) competition_id = 1 gave
  # HTTP 500 and this test expected an abort. The rebuilt site answers 200
  # with an empty view for an id it does not know (measured 20 Dec 2026), so
  # the honest result is zero rows with fetch_ok = TRUE. Failures that must
  # not read as empty (a rejected request, a block page, a missing day) are
  # covered offline in test-athletics-calendar-results-api.R.
  r <- athletics_calendar_results(1)
  expect_equal(nrow(r), 0L)
  expect_true(attr(r, "fetch_ok"))
})
