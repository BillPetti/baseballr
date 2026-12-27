# Rows copied verbatim out of the published mlb_lahman teams file: a National
# Association club (lg_id "NA"), a Federal League one, a moved franchise and
# two of today's.
teams_rows <- function() {
  data.frame(
    year_id = c(1871L, 1915L, 1957L, 2025L, 2025L),
    lg_id = c("NA", "FL", "NL", "NL", "AL"),
    team_id = c("BS1", "CHF", "BRO", "LAN", "NYA"),
    franch_id = c("BNA", "CHH", "LAD", "LAD", "NYY"),
    name = c("Boston Red Stockings", "Chicago Whales", "Brooklyn Dodgers",
             "Los Angeles Dodgers", "New York Yankees"),
    w = c(20L, 86L, 84L, 93L, 94L),
    team_id_br = c("BOS", "CHI", "BRO", "LAD", "NYY"),
    team_id_retro = c("BS1", "CHF", "BRO", "LAN", "NYA")
  )
}

test_that("load_mlb_team_ids() adds today's MLB and ESPN ids to every season", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_mocked_bindings(.read_parquet_url = function(url) teams_rows())
  x <- load_mlb_team_ids()
  expect_s3_class(x, "baseballr_data")
  expect_match(attr(x, "baseballr_type"), "SABR, CC BY-SA 3.0", fixed = TRUE)
  expect_identical(names(x), c(
    "year_id", "lg_id", "team_id", "franch_id", "name", "team_id_br",
    "team_id_retro", "mlb_team_id", "espn_team_id"
  ))
  expect_identical(x$mlb_team_id, c(NA, NA, 119L, 119L, 147L))
  expect_identical(x$espn_team_id, c(NA, NA, 19L, 19L, 10L))
})

test_that("load_mlb_team_ids() filters by season and league", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_mocked_bindings(.read_parquet_url = function(url) teams_rows())
  expect_identical(load_mlb_team_ids(2025)$team_id, c("LAN", "NYA"))
  expect_identical(load_mlb_team_ids(2025, league = "al")$team_id, "NYA")
  expect_identical(load_mlb_team_ids(TRUE, league = c("NA", "FL"))$year_id, c(1871L, 1915L))
  expect_error(load_mlb_team_ids("2025"), "vector of years")
  expect_error(load_mlb_team_ids(league = NA), "league id")
  expect_error(load_mlb_team_ids(2025, year = 2025), "must be empty")
})

test_that("load_mlb_team_ids() keeps its columns when the file cannot be read", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_mocked_bindings(.read_parquet_url = function(url) stop("HTTP status was '404 Not Found'"))
  expect_warning(x <- load_mlb_team_ids(2025), "teams.parquet")
  expect_equal(nrow(x), 0L)
  expect_type(x$mlb_team_id, "integer")
  expect_type(x$name, "character")
})

test_that("load_mlb_team_ids() writes to a database", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("DBI")
  written <- NULL
  local_mocked_bindings(.read_parquet_url = function(url) teams_rows())
  local_mocked_bindings(
    dbWriteTable = function(conn, name, value, ..., append = FALSE) {
      written <<- list(name = name, mlb_team_id = value$mlb_team_id, append = append)
    },
    .package = "DBI"
  )
  expect_null(load_mlb_team_ids(1957, dbConnection = "con", tablename = "ids"))
  expect_identical(written, list(name = "ids", mlb_team_id = 119L, append = TRUE))
})

test_that("load_mlb_team_ids() live: today's 30 clubs, and the ids agree with load_mlb_team_aliases()", {
  skip_load_test()
  skip_on_cran()
  skip_if_not_installed("arrow")
  x <- load_mlb_team_ids(2025)
  expect_equal(nrow(x), 30L)
  expect_false(anyNA(x$mlb_team_id) || anyNA(x$espn_team_id))
  expect_equal(anyDuplicated(x$mlb_team_id), 0L)
  expect_equal(anyDuplicated(x$espn_team_id), 0L)
  aliases <- load_mlb_team_aliases()
  mlb <- aliases[aliases$source == "mlb" & aliases$id_kind == "team", ]
  expect_equal(
    as.integer(mlb$source_id[match(x$espn_team_id, as.integer(mlb$team_id))]),
    x$mlb_team_id
  )
})
