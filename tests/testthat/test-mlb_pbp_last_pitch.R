# last.pitch.of.ab on two real games, cut to five at-bats each (fixtures/mlb_pbp/README.md).

last_pitch_payload <- function(game_pk = 778035) {
  path <- testthat::test_path("fixtures", "mlb_pbp", paste0("feed_live_", game_pk, ".json.gz"))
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
  # Counts and row order too: this game has events without a pitch number.
  expect_equal(x, mlb_pbp(game_pk = 778035), ignore_attr = c("baseballr_timestamp", "baseballr_type"))
})

test_that("mlb_pbp_diff() keeps each event in its own at-bat", {
  skip_on_cran()
  # In this game the last pitch of an at-bat has no endTime.
  local_mocked_bindings(mlb_api_call = last_pitch_payload(317873))
  expect_no_warning(
    x <- mlb_pbp_diff(317873, start_timecode = "20120417_000000", end_timecode = "20120417_010000")
  )
  expect_true(any(is.na(x$endTime)))

  ab <- as.integer(as.character(x$atBatIndex))
  expect_equal(as.vector(table(ab)), c(4, 1, 1, 5, 5))
  expect_equal(sort(ab[x$last.pitch.of.ab %in% "true"]), c(15, 16, 17, 19, 23))

  # At-bat 19 ends with the bases empty; the next one kept has a runner on first.
  expect_true(all(is.na(x$matchup.postOnFirst.id[ab == 19])))
  expect_false(anyNA(x$matchup.postOnFirst.id[ab != 19]))
  expect_equal(x, mlb_pbp(game_pk = 317873), ignore_attr = c("baseballr_timestamp", "baseballr_type"))
})

test_that("mlb_pbp_diff() reads a feed without end times", {
  skip_on_cran()
  payload <- last_pitch_payload(317873)
  no_end_times <- function(url, ...) {
    out <- payload(url)
    plays <- out$liveData$plays$allPlays
    plays$playEndTime <- NULL
    plays$playEvents <- lapply(plays$playEvents, function(e) e[setdiff(names(e), "endTime")])
    out$liveData$plays$allPlays <- plays
    out
  }
  local_mocked_bindings(mlb_api_call = no_end_times)
  x <- mlb_pbp_diff(317873, start_timecode = "20120417_000000", end_timecode = "20120417_010000")
  expect_equal(sort(as.integer(as.character(x$atBatIndex[x$last.pitch.of.ab %in% "true"]))), c(15, 16, 17, 19, 23))
})
