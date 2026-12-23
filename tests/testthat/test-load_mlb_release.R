# Offline tests for the per-season release loaders added for parity with
# sportsdataverse-py (R/load_mlb_release.R, R/load_ncaa_baseball_release.R and
# the two extra tables in R/mlb_model_loaders.R). rds_from_url() is stubbed to
# record the URLs; the column contracts are checked live against
# sportsdataverse-py in test-load_parity_sdvpy.R.

release_url <- function(tag, stem, season) {
  paste0("https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
         tag, "/", stem, "_", season, ".rds")
}

# loader, release tag, file stem, first season, last season
release_loaders <- list(
  list("load_mlb_pbp", "mlb_pbp", "mlb_pbp", 1988, most_recent_mlb_season()),
  list("load_mlb_pitches", "mlb_pitches", "mlb_pitches", 1988, most_recent_mlb_season()),
  list("load_mlb_runners", "mlb_runners", "mlb_runners", 1988, most_recent_mlb_season()),
  list("load_mlb_schedule", "mlb_schedules", "mlb_schedule", 1988, most_recent_mlb_season()),
  list("load_mlb_statcast", "mlb_statcast", "mlb_statcast", 2015, most_recent_mlb_season()),
  list("load_umpire_ids", "mlb_officials", "mlb_officials", 1988, most_recent_mlb_season()),
  list("load_mlb_leverage_index", "mlb_game_state", "mlb_leverage_index", 2020, most_recent_mlb_season()),
  list("load_mlb_oaa_direction", "mlb_fielding_models", "mlb_oaa_direction", 2015, most_recent_mlb_season()),
  list("load_ncaa_baseball_games", "ncaa_baseball_games", "ncaa_baseball_games", 2012, most_recent_ncaa_baseball_season()),
  list("load_ncaa_baseball_linescore", "ncaa_baseball_linescore", "ncaa_baseball_linescore", 2012, most_recent_ncaa_baseball_season()),
  list("load_ncaa_baseball_player_stats", "ncaa_baseball_player_stats", "ncaa_baseball_player_stats", 2012, most_recent_ncaa_baseball_season()),
  list("load_ncaa_baseball_rosters", "ncaa_baseball_rosters", "ncaa_baseball_rosters", 2011, most_recent_ncaa_baseball_season()),
  list("load_ncaa_baseball_situational_stats", "ncaa_baseball_situational_stats", "ncaa_baseball_situational_stats", 2012, most_recent_ncaa_baseball_season()),
  list("load_ncaa_baseball_team_stats", "ncaa_baseball_team_stats", "ncaa_baseball_team_stats", 2012, most_recent_ncaa_baseball_season()),
  list("load_ncaa_baseball_teams", "ncaa_baseball_teams", "ncaa_baseball_teams", 2011, most_recent_ncaa_baseball_season())
)

test_that("load_ncaa_baseball_teams() keeps the all-years lookup when seasons is NULL", {
  skip_on_cran()
  seen <- character()
  local_mocked_bindings(rds_from_url = function(url) {
    seen <<- c(seen, url)
    data.table::data.table()
  })
  x <- load_ncaa_baseball_teams()
  expect_s3_class(x, "baseballr_data")
  expect_equal(seen, paste0("https://raw.githubusercontent.com/sportsdataverse/baseballr-data/",
                            "main/ncaa/teams_info/ncaa_team_lookup.rds"))
})

test_that("release loaders read {tag}/{stem}_{season}.rds and validate seasons", {
  skip_on_cran()
  for (l in release_loaders) {
    fn <- getExportedValue("baseballr", l[[1]])
    seen <- character()
    local_mocked_bindings(rds_from_url = function(url) {
      seen <<- c(seen, url)
      data.table::data.table()
    })
    x <- fn(seasons = l[[5]])
    expect_s3_class(x, "baseballr_data")
    expect_equal(seen, release_url(l[[2]], l[[3]], l[[5]]), info = l[[1]])

    seen <- character()
    fn(seasons = TRUE)
    expect_equal(seen, release_url(l[[2]], l[[3]], l[[4]]:l[[5]]), info = l[[1]])

    expect_error(fn(seasons = l[[4]] - 1), "seasons >= min_season", info = l[[1]])
    expect_error(fn(seasons = l[[5]] + 1), "seasons <= max_season", info = l[[1]])
  }
})

test_that("release loaders write to a database instead of returning", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  rows <- readRDS(test_path("fixtures", "statcast_one_game.rds"))
  local_mocked_bindings(rds_from_url = function(url) data.table::as.data.table(rows))
  written <- NULL
  local_mocked_bindings(
    dbWriteTable = function(conn, name, value, ...) {
      written <<- list(conn = conn, name = name, value = value, dots = list(...))
      TRUE
    },
    .package = "DBI"
  )
  expect_null(load_mlb_statcast(2024, dbConnection = "con", tablename = "statcast"))
  expect_equal(written$name, "statcast")
  expect_equal(nrow(written$value), nrow(rows))
  expect_type(written$value$on_1b, "integer")
  expect_true(isTRUE(written$dots$append))
})

test_that("load_mlb_statcast() returns the runner ids as integers", {
  skip_on_cran()
  # every pitch of one real 2024 game, with the runner ids as doubles the way
  # the mlb_statcast release stores them
  rows <- data.table::as.data.table(readRDS(test_path("fixtures", "statcast_one_game.rds")))
  for (col in c("on_1b", "on_2b", "on_3b")) data.table::set(rows, j = col, value = as.double(rows[[col]]))
  local_mocked_bindings(rds_from_url = function(url) data.table::copy(rows))
  x <- load_mlb_statcast(2024)
  for (col in c("on_1b", "on_2b", "on_3b")) {
    expect_type(x[[col]], "integer")
    expect_equal(x[[col]], as.integer(rows[[col]]))
  }
  expect_true(any(!is.na(x$on_1b)))
  expect_equal(nrow(x), nrow(rows))
})

test_that("load_ncaa_baseball_teams() errors on a stray argument instead of ignoring it", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = function(url) data.table::data.table())
  expect_error(load_ncaa_baseball_teams(2024, "con", "tbl"), class = "rlib_error_dots_nonempty")
  expect_error(load_ncaa_baseball_teams(NULL, "con"), class = "rlib_error_dots_nonempty")
})

test_that("an unpublished season writes nothing to the database", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  local_mocked_bindings(.read_rds_url = function(url) stop("HTTP status was '404 Not Found'"))
  written <- FALSE
  local_mocked_bindings(dbWriteTable = function(...) { written <<- TRUE; TRUE }, .package = "DBI")
  expect_warning(
    expect_null(load_mlb_oaa(2024, season_type = "postseason", dbConnection = "con", tablename = "oaa")),
    "404"
  )
  expect_false(written)
})

test_that("a release file that fails to download warns and is left out", {
  skip_on_cran()
  local_mocked_bindings(.read_rds_url = function(url) stop("HTTP status was '404 Not Found'"))
  expect_warning(x <- load_mlb_leverage_index(2020), "404")
  expect_equal(nrow(x), 0)
})

test_that("load_mlb_team_aliases reads the season-less csv with team_id as character", {
  skip_on_cran()
  seen <- character()
  local_mocked_bindings(csv_from_url = function(input, ...) {
    seen <<- c(seen, input)
    # two rows copied verbatim from the published mlb_team_aliases.csv
    data.table::fread(text = paste(
      "league,team_id,team_id_source,source,source_id,id_kind,name_kind,value,valid_from,valid_to,match_method,evidence",
      "mlb,1,espn,cbs,302,team,abbreviation,BAL,2026,2026,exact_name,raw/team_aliases/cbs/mlb.csv.gz (https://api.cbssports.com/napi/resource/league/teams/52)",
      "mlb,1,espn,fox,1,team,name,Baltimore Orioles,2026,2026,exact_name,raw/team_aliases/fox/mlb.csv.gz (https://api.foxsports.com/bifrost/v1/mlb/league/teamnav)",
      sep = "\n"
    ), ...)
  })
  x <- load_mlb_team_aliases()
  expect_equal(seen, paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_groups/mlb_team_aliases.csv"
  ))
  expect_s3_class(x, "baseballr_data")
  expect_equal(colnames(x), names(.groups_col_classes$team_aliases))
  expect_type(x$team_id, "character")
  expect_equal(x$team_id, c("1", "1"))
  expect_type(x$valid_from, "integer")
})
