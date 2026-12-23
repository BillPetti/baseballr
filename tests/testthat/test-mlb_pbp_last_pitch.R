# last.pitch.of.ab on a real game, cut to five at-bats (fixtures/mlb_pbp/README.md).

last_pitch_payload <- function() {
  path <- testthat::test_path("fixtures", "mlb_pbp", "feed_live_778035.json.gz")
  function(url, ...) {
    jsonlite::fromJSON(readLines(gzfile(path), warn = FALSE, encoding = "UTF-8"))
  }
}

expect_last_pitch <- function(x) {
  pitch <- x$isPitch
  flag <- x$last.pitch.of.ab
  expect_type(flag, "character")
  expect_true(all(is.na(flag[!pitch])))
  expect_false(anyNA(flag[pitch]))

  # At-bats 32 and 79 have no pitch, so nothing in them is the last one.
  ab <- as.integer(as.character(x$atBatIndex))
  expect_setequal(ab, c(0, 1, 32, 77, 79))
  expect_identical(sort(ab[flag %in% "true"]), c(0L, 1L, 77L))

  last <- tapply(x$pitchNumber[pitch], ab[pitch], max)
  expect_equal(x$pitchNumber[flag %in% "true"][order(ab[flag %in% "true"])], as.vector(last))
}

test_that("mlb_pbp() marks the last pitch of every at-bat that has one", {
  skip_on_cran()
  local_mocked_bindings(mlb_api_call = last_pitch_payload())
  expect_no_warning(x <- mlb_pbp(game_pk = 778035))
  expect_last_pitch(x)
})

test_that("mlb_pbp_diff() marks the last pitch the same way", {
  skip_on_cran()
  local_mocked_bindings(mlb_api_call = last_pitch_payload())
  expect_no_warning(
    x <- mlb_pbp_diff(778035, start_timecode = "20250601_000000", end_timecode = "20250601_010000")
  )
  expect_last_pitch(x)
})
