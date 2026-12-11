# season_type on the MLB model-table loaders: the regular-season tables keep
# their {stem}_{season} assets and the postseason tables read
# {stem}_postseason_{season} under the same release tag.
#
# fixtures/mlb_release/season_type_urls.json is a copy of sportsdataverse-py's
# tests/fixtures/mlb_release/season_type_urls.json, the R <-> Python parity
# contract: sdv-py asserts its loaders read each `parquet_url`, and this file
# asserts the R loaders read each `rds_url` for the same (loader, season_type,
# season). Offline: rds_from_url() is mocked to record the URLs.

skip_on_cran()

season_type_cases <- function() {
  jsonlite::fromJSON(
    test_path("fixtures", "mlb_release", "season_type_urls.json"),
    simplifyDataFrame = TRUE
  )
}

record_urls <- function(env = parent.frame()) {
  seen <- character()
  local_mocked_bindings(
    rds_from_url = function(url) {
      seen <<- c(seen, url)
      data.table::data.table(season = 2024L)
    },
    .env = env
  )
  function() seen
}

test_that("each loader reads the same asset per season type as sportsdataverse-py", {
  cases <- season_type_cases()
  expect_gt(nrow(cases), 0)
  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]
    seen <- record_urls()
    fn <- getExportedValue("baseballr", case$loader)
    fn(case$season, season_type = case$season_type)
    expect_identical(seen(), case$rds_url,
                     label = paste(case$loader, case$season_type, case$season))
  }
})

test_that("the fixture covers every season-typed loader in both season types", {
  cases <- season_type_cases()
  typed <- c("load_mlb_expected_stats", "load_mlb_expected_hr", "load_mlb_oaa",
             "load_mlb_oaa_direction", "load_mlb_catcher_framing", "load_mlb_xera",
             "load_mlb_stuff_plus", "load_mlb_command_plus")
  got <- unique(paste(cases$loader, cases$season_type))
  expect_setequal(got, as.vector(outer(typed, c("regular", "postseason"), paste)))
  for (fn in typed) {
    expect_identical(formals(getExportedValue("baseballr", fn))$season_type, "regular",
                     label = fn)
  }
})

test_that("season_type defaults to the regular-season asset", {
  seen <- record_urls()
  load_mlb_xera(c(2023, 2024))
  expect_identical(seen(), paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_pitching_models/mlb_xera_", c(2023, 2024), ".rds"
  ))
})

test_that("an unknown season_type errors before any download", {
  for (bad in list("Postseason", "post", "spring", "R", NA_character_, c("regular", "postseason"), 1)) {
    seen <- record_urls()
    expect_error(load_mlb_expected_stats(2024, season_type = bad), "season_type")
    expect_length(seen(), 0)
  }
})

test_that("a postseason table carries a postseason description", {
  record_urls()
  out <- load_mlb_oaa(2024, season_type = "postseason")
  expect_match(attr(out, "baseballr_type"), "^MLB postseason outs above average")
  out <- load_mlb_oaa(2024)
  expect_match(attr(out, "baseballr_type"), "^MLB outs above average")
})

test_that("a named season_type reads by its value, not its name", {
  seen <- record_urls()
  load_mlb_xera(2024, season_type = c(a = "regular"))
  expect_match(seen(), "/mlb_xera_2024\\.rds$")
  seen <- record_urls()
  load_mlb_xera(2024, season_type = c(a = "postseason"))
  expect_match(seen(), "/mlb_xera_postseason_2024\\.rds$")
})

test_that("a positional or misspelled season_type errors instead of being ignored", {
  dots <- "rlib_error_dots_nonempty"
  typed <- c("load_mlb_expected_stats", "load_mlb_expected_hr", "load_mlb_oaa",
             "load_mlb_oaa_direction", "load_mlb_catcher_framing", "load_mlb_xera",
             "load_mlb_stuff_plus", "load_mlb_command_plus")
  release <- c("load_mlb_pbp", "load_mlb_pitches", "load_mlb_runners",
               "load_mlb_schedule", "load_mlb_statcast", "load_ncaa_baseball_games",
               "load_ncaa_baseball_linescore", "load_ncaa_baseball_player_stats",
               "load_ncaa_baseball_rosters", "load_ncaa_baseball_situational_stats",
               "load_ncaa_baseball_team_stats")
  for (fn in c(typed, release)) {
    seen <- record_urls()
    f <- getExportedValue("baseballr", fn)
    expect_error(f(2024, "postseason"), class = dots, label = fn)
    expect_error(f(2024, seasontype = "postseason"), class = dots, label = fn)
    expect_length(seen(), 0)
  }
})

test_that("regular-season-only tables take no season_type", {
  regular_only <- c("load_mlb_batter_projection", "load_mlb_re24_matrix",
                    "load_mlb_we_table", "load_mlb_wpa", "load_mlb_leverage_index")
  for (fn in regular_only) {
    seen <- record_urls()
    f <- getExportedValue("baseballr", fn)
    expect_null(formals(f)$season_type, label = fn)
    expect_error(f(2024, season_type = "postseason"), class = "rlib_error_dots_nonempty", label = fn)
    expect_error(f(2024, season_type = "regular"), class = "rlib_error_dots_nonempty", label = fn)
    expect_length(seen(), 0)
    expect_no_error(f(2024))
  }
})

test_that("an unpublished postseason asset comes back empty with a warning", {
  local_mocked_bindings(.read_rds_url = function(url) {
    stop("cannot open URL '", url, "': HTTP status was '404 Not Found'")
  })
  expect_warning(
    out <- load_mlb_oaa(2024, season_type = "postseason"),
    "Failed to read"
  )
  expect_equal(nrow(out), 0)
  # documented: no columns either (sdv-py keeps its schema; R has none to use)
  expect_equal(ncol(out), 0)
})

test_that("load_mlb_oaa_direction accepts the 2015 floor like the other fielding tables", {
  seen <- record_urls()
  load_mlb_oaa_direction(2015)
  expect_match(seen(), "mlb_oaa_direction_2015\\.rds$")
  expect_error(load_mlb_oaa_direction(2014))
})
