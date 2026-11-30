# rds_from_url() must not return a malformed frame when a release .rds holds
# arrow ALTREP vectors and arrow is not installed (#457). Fixtures are built by
# data-raw/rds_guard_fixtures.R from the real ncaa_baseball_games_2024 release
# (see fixtures/rds_guard/README.md).

guard_fixture <- function(name) test_path("fixtures", "rds_guard", name)
games_url <- paste0("https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
                    "ncaa_baseball_games/ncaa_baseball_games_2024.rds")

test_that("a frame whose columns lost their rows warns with the fix and is dropped", {
  skip_on_cran()
  # what readRDS() returns for the ALTREP file in a session without arrow
  local_mocked_bindings(.read_rds_url = function(url) readRDS(guard_fixture("altrep_read_without_arrow.rds")))
  expect_warning(x <- rds_from_url(games_url), "install the arrow package", class = "baseballr_warning")
  expect_s3_class(x, "data.table")
  expect_equal(nrow(x), 0)
  expect_equal(ncol(x), 0)
})

test_that("the warning names the file, the columns and the issue", {
  skip_on_cran()
  local_mocked_bindings(.read_rds_url = function(url) readRDS(guard_fixture("altrep_read_without_arrow.rds")))
  w <- tryCatch(rds_from_url(games_url), warning = function(w) w)
  msg <- conditionMessage(w)
  expect_match(msg, "ncaa_baseball_games_2024.rds", fixed = TRUE)
  expect_match(msg, "game_key", fixed = TRUE)
  expect_match(msg, "3 rows", fixed = TRUE)
  expect_match(msg, "issues/457", fixed = TRUE)
})

test_that("a loader drops the unreadable file and keeps the others", {
  skip_on_cran()
  good <- readRDS(test_path("fixtures", "statcast_one_game.rds"))
  local_mocked_bindings(.read_rds_url = function(url) {
    if (grepl("_2023", url)) readRDS(guard_fixture("altrep_read_without_arrow.rds")) else good
  })
  expect_warning(x <- load_ncaa_baseball_pbp(2023:2024), "arrow")
  expect_equal(nrow(x), nrow(good))
})

test_that("the ALTREP file reads whole with arrow and is caught without it", {
  skip_on_cran()
  path <- guard_fixture("altrep_strings.rds")
  if (requireNamespace("arrow", quietly = TRUE)) {
    x <- .read_rds_quietly(path)
    expect_equal(nrow(x), 3)
    expect_true(.release_frame_ok(x, path))
    expect_equal(unname(lengths(unclass(x))), rep(3L, ncol(x)))
  } else {
    # the one-per-column ALTVEC warnings are muffled; the guard reports once
    expect_no_warning(x <- .read_rds_quietly(path))
    expect_warning(ok <- .release_frame_ok(x, path), "install the arrow package")
    expect_false(ok)
  }
})

test_that("a well-formed frame passes the guard silently", {
  skip_on_cran()
  good <- readRDS(test_path("fixtures", "statcast_one_game.rds"))
  expect_no_warning(expect_true(.release_frame_ok(good, games_url)))
  expect_true(.release_frame_ok(list(a = 1), games_url))
})
