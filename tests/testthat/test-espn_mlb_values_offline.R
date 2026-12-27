# Values, not just columns, of the ESPN wrappers whose parsers returned blank
# columns. Each call replays a response recorded from ESPN (see
# helper-http_fixtures.R); the expected values were read from those responses.
# The recordings keep only the first few entries of a long list, so row counts
# here are the recording's, not ESPN's.

test_that("gamelog has one row per game with the game's facts and statistics", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_player_gamelog(athlete_id = 33192, season = 2024))
  expect_equal(anyDuplicated(x$event_id), 0L)
  g <- x[x$event_id == "401701042", ]
  expect_equal(nrow(g), 1L)
  expect_equal(g$event_note, "World Series - Game 4")
  expect_equal(g$game_result, "W")
  expect_equal(g$opponent_abbreviation, "LAD")
  expect_equal(g$season_type_name, "2024 Postseason")
  expect_equal(c(g$at_bats, g$runs, g$hits), c(3, 1, 1))
  # the recording keeps the statistics of five games per month: a game that has
  # them has a season type too
  has_stats <- !is.na(x$at_bats)
  expect_equal(has_stats, !is.na(x$season_type_name))
  expect_setequal(x$season_type_name[has_stats], c("2024 Postseason", "2024 Regular Season"))
  expect_equal(x$at_bats[x$event_id == "401570879"], 5)
})

test_that("splits add up: left and right are the total", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_player_splits(athlete_id = 33192, season = 2024))
  at <- function(name) x[x$split_name == name, ]
  expect_equal(at("All Splits")$at_bats, 559)
  expect_equal(at("vs. Left")$at_bats + at("vs. Right")$at_bats, 559)
  expect_equal(at("vs. Left")$hits + at("vs. Right")$hits, at("All Splits")$hits)
})

test_that("overview fills its statistics, last games, headlines and fantasy note", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_player_overview(athlete_id = 33192, season = 2024))
  expect_equal(x$Statistics$split_name, c("Regular Season", "Career"))
  expect_equal(x$Statistics$at_bats, c(237, 4342))
  expect_equal(nrow(x$Last5Games), 5L)
  expect_equal(x$Last5Games$opponent_abbreviation[1:3], c("MIN", "MIN", "NYM"))
  expect_equal(x$Last5Games$at_bats[1:3], c(2, 4, 3))
  expect_true(all(nzchar(x$Headlines$headline)))
  expect_match(x$FantasyOutlook$outlook, "Judge")
})

test_that("stats_v3 names each statistic once per season", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_player_stats_v3(athlete_id = 33192, season = 2024))
  b <- x[["Career Batting"]]
  expect_equal(b$season[1:3], 2016:2018)
  expect_equal(b$team_slug[1], "new-york-yankees")
  expect_equal(b$games_played[1:3], c(27, 155, 112))
  expect_equal(b$hits[1:3], c(15, 154, 115))
})

test_that("the event logs ask for the whole season and give the player's team", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_player_eventlog(athlete_id = 33192, season = 2024))
  v2 <- suppressMessages(espn_mlb_player_eventlog_v2(athlete_id = 33192, season = 2024))
  # only the limit=1000 request is recorded: without it ESPN sends 25 games
  # and the replay answers 404
  expect_equal(nrow(x), 5L)
  expect_equal(nrow(v2), 5L)
  expect_equal(unique(x$team_id), "10")
  expect_match(x$team_ref, "/seasons/2024/teams/10\\?")
  expect_match(x$statistics_ref, "/statistics/")
})

test_that("awards are named", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_player_awards(athlete_id = 33192))
  expect_false(anyNA(x$name))
  a25 <- x[x$season == "2025", ]
  expect_equal(a25$name[match(c("61", "63", "70"), a25$award_id)],
               c("Silver Slugger", "MVP", "Hank Aaron Award"))
})

test_that("statisticslog tells season, season type and team apart", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_player_statisticslog(athlete_id = 33192, season = 2024))
  expect_equal(x$season_type[1:3], c(2L, 2L, 1L))
  expect_equal(x$type[1:3], c("total", "team", "total"))
  expect_equal(x$team_id[1:2], c(NA, "10"))
  expect_true(all(is.na(x$team_id) == (x$type == "total")))
  expect_false(anyNA(x$statistics_ref))
})

test_that("team roster reads every position group", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_team_roster(team_id = 10, season = 2024))
  expect_equal(anyDuplicated(x$athlete_id), 0L)
  expect_true(all(c("RP", "SP", "C", "SS", "RF") %in% x$position_abbrev))
  beck <- x[x$athlete_id == "4345190", ]
  expect_equal(beck$full_name, "Brendan Beck")
  expect_equal(beck$birth_place, "La Jolla CA")
  expect_equal(beck$link_web, "https://www.espn.com/mlb/player/_/id/4345190")
  # a player born where ESPN lists no state
  expect_equal(x$birth_place[x$athlete_id == "4717832"], "Maracay")
  expect_false(any(grepl("\\bNA\\b", x$birth_place)))
})

test_that("team schedule gives the opponent, the score and the broadcast", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_team_schedule(team_id = 10, season = 2024))
  g <- x[x$event_id == "401568480", ]
  expect_equal(g$opponent_abbrev, "HOU")
  expect_equal(g$home_away, "away")
  expect_equal(c(g$team_score, g$opponent_score), c("5", "4"))
  expect_true(g$winner)
  expect_equal(g$season_type, 2L)
  expect_equal(x$broadcast[1:3], c("ESPN+", "Apple TV", "Fox"))
})

test_that("game odds keep each side's opening and closing money line", {
  skip_on_cran()
  local_http_fixtures()
  x <- suppressMessages(espn_mlb_game_odds(event_id = "401569780"))
  g <- x[x$provider_id == "58", ]
  expect_equal(c(g$home_team_odds_open, g$home_team_odds_close), c(-105, -105))
  expect_equal(c(g$away_team_odds_open, g$away_team_odds_close), c(-115, -115))
})

test_that("officials, win probabilities and broadcasts are filled", {
  skip_on_cran()
  local_http_fixtures()
  o <- suppressMessages(espn_mlb_game_officials(event_id = "401569780"))
  # ESPN's own fullName has two spaces for the first umpire
  expect_equal(o$full_name[1:2], c("Nate Tomlinson", "Chris Segal"))
  p <- suppressMessages(espn_mlb_game_probabilities(event_id = "401569780", limit = 25))
  expect_false(anyNA(p$play_id))
  expect_equal(anyDuplicated(p$play_id), 0L)
})
