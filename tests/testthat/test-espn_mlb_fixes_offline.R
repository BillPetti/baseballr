# ESPN MLB parser faults found while porting the wrappers to sportsdataverse-py.
# Fixtures are real ESPN responses. `pbp_401569776.json` is the header and twelve
# plays around a bases-loaded at-bat of game 401569776 (2024-07-04).

pbp_fixture <- function() {
  path <- testthat::test_path("fixtures", "espn_mlb_bugs", "pbp_401569776.json")
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

test_that("pbp gives each side its own overall record, whichever ESPN lists first", {
  skip_on_cran()
  json <- pbp_fixture()
  header <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  sides <- header$header$competitions[[1]]$competitors
  expect_identical(vapply(sides, `[[`, "", "homeAway"), c("home", "away"))
  total <- vapply(sides, function(s) s$record[[1]]$summary, "")
  dark <- vapply(sides, function(s) s$team$logos[[2]]$href, "")
  logo <- vapply(sides, function(s) s$team$logos[[1]]$href, "")
  # ESPN has listed the home side first in every game checked, so the other
  # order is this game with its two sides swapped
  swapped <- header
  swapped$header$competitions[[1]]$competitors <- rev(sides)
  swapped <- jsonlite::toJSON(swapped, auto_unbox = TRUE, null = "null", digits = NA)

  x <- helper_espn_mlb_pbp(json)
  y <- helper_espn_mlb_pbp(as.character(swapped))
  for (df in list(x, y)) {
    expect_identical(unique(df$home_team_record), total[[1]])
    expect_identical(unique(df$away_team_record), total[[2]])
    expect_identical(unique(df$home_team_logo), logo[[1]])
    expect_identical(unique(df$away_team_logo), logo[[2]])
    expect_identical(unique(df$home_team_logo_dark), dark[[1]])
    expect_identical(unique(df$away_team_logo_dark), dark[[2]])
  }
  side_cols <- grep("^(home|away)_team_", names(x), value = TRUE)
  expect_identical(lapply(side_cols, function(col) y[[col]]), lapply(side_cols, function(col) x[[col]]))
})

test_that("pbp keeps the pitcher, the batter and all three runners", {
  skip_on_cran()
  json <- pbp_fixture()
  plays <- jsonlite::fromJSON(json, simplifyVector = FALSE)$plays
  x <- helper_espn_mlb_pbp(json)
  expect_equal(nrow(x), length(plays))
  expect_identical(max(lengths(lapply(plays, `[[`, "participants"))), 5L)
  for (i in 1:5) {
    listed <- vapply(plays, function(p) {
      if (length(p$participants) < i) return(NA_integer_)
      as.integer(p$participants[[i]]$athlete$id)
    }, integer(1))
    expect_identical(x[[paste0("athlete_id_", i)]], listed)
  }
})

test_that("pbp has all five athlete columns when no play had a runner", {
  skip_on_cran()
  payload <- jsonlite::fromJSON(pbp_fixture(), simplifyVector = FALSE)
  payload$plays <- lapply(payload$plays, function(p) {
    p$participants <- p$participants[seq_len(min(2, length(p$participants)))]
    p
  })
  json <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", digits = NA)
  x <- helper_espn_mlb_pbp(as.character(json))
  expect_in(paste0("athlete_id_", 1:5), names(x))
  expect_false(anyNA(x$athlete_id_2))
  expect_true(all(is.na(x$athlete_id_3)))
  expect_type(x$athlete_id_5, "integer")
})

test_that("espn_mlb_wp() returns an empty frame, not the raw list, without win probability", {
  skip_on_cran()
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  # this response has plays but no win probability block
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200L, url = req$url,
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw(enc2utf8(pbp_fixture()))
    )
  })
  x <- NULL
  expect_message(x <- espn_mlb_wp(game_id = 401569776), "Error")
  expect_s3_class(x, "data.frame")
  expect_identical(nrow(x), 0L)
})

test_that("season_type is matched whatever its case, as it is validated", {
  skip_on_cran()
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  requested <- character()
  httr2::local_mocked_responses(function(req) {
    requested <<- c(requested, req$url)
    httr2::response(status_code = 404L, url = req$url)
  })
  suppressMessages({
    espn_mlb_team_stats(team_id = 10, year = 2025, season_type = "Postseason")
    espn_mlb_player_stats(athlete_id = 33192, year = 2025, season_type = "Postseason")
    espn_mlb_team_stats(team_id = 10, year = 2025, season_type = "Regular")
  })
  expect_match(requested[[1]], "/types/3/teams/10/", fixed = TRUE)
  expect_match(requested[[2]], "/types/3/athletes/33192/", fixed = TRUE)
  expect_match(requested[[3]], "/types/2/teams/10/", fixed = TRUE)
})

test_that("catalogs ESPN serves as links carry their ids", {
  skip_on_cran()
  local_http_fixtures()
  coaches <- suppressMessages(espn_mlb_coaches(season = 2024))
  expect_identical(coaches$coach_id, c("290", "413", "346", "257", "192"))
  expect_identical(coaches$full_name[[5]], "Stephen Vogt")
  expect_identical(coaches$experience, c(2L, 1L, 1L, 2L, 3L))
  # in the 2024 list ESPN gives a team to Vogt only
  expect_identical(coaches$team_id, c(NA, NA, NA, NA, "5"))

  for (venues in list(
    suppressMessages(espn_mlb_venues()),
    suppressMessages(espn_college_baseball_venues())
  )) {
    expect_false(anyNA(venues$venue_id))
    expect_true(all(mapply(grepl, paste0("/venues/", venues$venue_id), venues$ref_url)))
    expect_false(anyNA(venues$name))
    expect_false(anyNA(venues$full_name))
    expect_false(anyNA(venues$indoor))
  }
  for (seasons in list(
    suppressMessages(espn_mlb_seasons()),
    suppressMessages(espn_college_baseball_seasons())
  )) {
    expect_identical(nrow(seasons), 5L)
    expect_type(seasons$season, "integer")
    expect_false(anyNA(seasons$season))
    expect_true(all(mapply(grepl, paste0("/seasons/", seasons$season), seasons$ref_url)))
    expect_match(seasons$start_date, "^[0-9]{4}-[0-9]{2}-[0-9]{2}T")
    expect_false(anyNA(seasons$display_name))
    expect_type(seasons$season_type_count, "integer")
    expect_false(anyNA(seasons$season_type_count))
  }
})

test_that("a coach whose record fails keeps the id, and one warning names the cause", {
  skip_on_cran()
  local_http_fixtures()
  base <- "http://sports.core.api.espn.com/v2/sports/baseball/leagues/mlb/seasons/2024/coaches/"
  urls <- paste0(base, c("192?lang=en&region=us", "999998", "999999"))
  warned <- testthat::capture_warnings(rows <- .espn_baseball_coach_rows(urls))
  expect_length(warned, 1L)
  expect_match(warned, "2 of 3 coaches: ids 999998 and 999999", fixed = TRUE)
  expect_match(warned, "404")
  expect_identical(rows$coach_id, c("192", "999998", "999999"))
  expect_identical(rows$full_name, c("Stephen Vogt", NA, NA))
})
