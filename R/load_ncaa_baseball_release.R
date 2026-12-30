# Loaders for the NCAA baseball box-score releases built by
# sportsdataverse/baseballr-data from stored stats.ncaa.org pages (tags
# ncaa_baseball_{games,linescore,player_stats,rosters,situational_stats,team_stats})
# on the sportsdataverse-data GitHub releases. Same assets as
# sportsdataverse-py's load_ncaa_baseball_*(): sportsdataverse-py reads the .parquet,
# these read the .rds of the same release and season.
# test-load_parity_sdvpy.R checks the two agree. Reading a release does not
# touch stats.ncaa.org.

#' @title
#' **Load NCAA baseball games (one row per game) from the SportsDataverse data repo**
#' @rdname load_ncaa_baseball_games
#' @description One row per NCAA baseball game in a season with its
#'   final score, from stats.ncaa.org box scores, published per season to the
#'   `ncaa_baseball_games` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   `game_key` joins it to the other `load_ncaa_baseball_*()` box-score tables
#'   and to [load_ncaa_baseball_pbp()].
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2012)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name     |types     |description |
#'    |:------------|:---------|:-----------|
#'    |game_key     |character |NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball_* tables. |
#'    |contest_id   |character |stats.ncaa.org contest id of the game (the same value as `game_key`). |
#'    |game_pbp_id  |integer   |stats.ncaa.org play-by-play page id; `NA` when not captured. |
#'    |season       |integer   |Season (calendar year). |
#'    |source       |character |How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
#'    |espn_game_id |character |ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
#'    |away_team    |character |Away team name as stats.ncaa.org shows it. |
#'    |away_final   |integer   |Final runs scored by the away team. |
#'    |home_team    |character |Home team name as stats.ncaa.org shows it. |
#'    |home_final   |integer   |Final runs scored by the home team. |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_ncaa_baseball_games(2020))
#' }
load_ncaa_baseball_games <- function(seasons = most_recent_ncaa_baseball_season(), ...,
                                     dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "ncaa_baseball_games", "ncaa_baseball_games", 2012,
    "NCAA baseball games from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    max_season = most_recent_ncaa_baseball_season())
}

#' @title
#' **Load NCAA baseball line scores (runs by inning) from the SportsDataverse data repo**
#' @rdname load_ncaa_baseball_linescore
#' @description One row per team per inning of every NCAA baseball
#'   game in a season, from stats.ncaa.org box scores, published per season to
#'   the `ncaa_baseball_linescore` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2012)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name     |types     |description |
#'    |:------------|:---------|:-----------|
#'    |contest_id   |character |stats.ncaa.org contest id of the game (the same value as `game_key`). |
#'    |team         |character |Team name as stats.ncaa.org shows it. |
#'    |home_away    |character |`home` or `away`. |
#'    |inning       |character |Inning number (1-based; extra innings continue the sequence). |
#'    |runs         |integer   |Runs the team scored in the inning; `NA` for an inning not batted (e.g. the home half of the 9th when ahead). |
#'    |runs_total   |integer   |Total runs scored by the team across the whole game. |
#'    |hits         |integer   |Team hits for the game (repeated on every inning row). |
#'    |errors       |integer   |Team errors for the game (repeated on every inning row). |
#'    |game_date    |character |Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
#'    |venue        |character |Venue and city as stats.ncaa.org shows it (the same text as `location`). |
#'    |attendance   |integer   |Reported attendance. |
#'    |source       |character |How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
#'    |espn_game_id |character |ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
#'    |game_key     |character |NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball_* tables. |
#'    |location     |character |Venue and city as stats.ncaa.org shows it. |
#'    |season       |integer   |Season (calendar year). |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_ncaa_baseball_linescore(2020))
#' }
load_ncaa_baseball_linescore <- function(seasons = most_recent_ncaa_baseball_season(), ...,
                                         dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "ncaa_baseball_linescore", "ncaa_baseball_linescore", 2012,
    "NCAA baseball line scores from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    max_season = most_recent_ncaa_baseball_season())
}

#' @title
#' **Load NCAA baseball player box scores from the SportsDataverse data repo**
#' @rdname load_ncaa_baseball_player_stats
#' @description One row per player per box-score section (`batting`,
#'   `pitching`, `fielding`) of every NCAA baseball game in a
#'   season, from stats.ncaa.org box scores, published per season to the
#'   `ncaa_baseball_player_stats` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   A stat that does not apply to the row's section is `NA`.
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2012)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name      |types     |description |
#'    |:-------------|:---------|:-----------|
#'    |contest_id    |character |stats.ncaa.org contest id of the game (the same value as `game_key`). |
#'    |team_id       |character |stats.ncaa.org id of the team that season, as in [load_ncaa_baseball_rosters()] (which lacks some lower-division opponents). `NA` for an opponent outside the NCAA. |
#'    |number        |character |Jersey number. |
#'    |name          |character |Player name as the box score shows it. |
#'    |position      |character |Position the NCAA baseball feed reports for the player. |
#'    |r             |character |Runs scored. |
#'    |ab            |character |At bats. |
#'    |h             |character |Hits (batting) or hits allowed (pitching). |
#'    |2b            |character |Doubles hit by the batter. |
#'    |3b            |character |Triples hit by the batter. |
#'    |tb            |character |Total bases accumulated by the batter. |
#'    |hr            |character |Home runs. |
#'    |rbi           |character |Runs batted in. |
#'    |bb            |character |Walks (batting) or walks allowed (pitching). |
#'    |hbp           |character |Times the batter was hit by a pitch. |
#'    |sf            |character |Sacrifice flies hit by the batter. |
#'    |sh            |character |Sacrifice hits (bunts) laid down by the batter. |
#'    |k             |character |Strikeouts (batting). |
#'    |opp_dp        |character |Double plays turned by the opposing defense against this side. |
#'    |cs            |character |Times the baserunner was caught stealing. |
#'    |picked        |character |Times the baserunner was picked off. |
#'    |sb            |character |Stolen bases by the baserunner. |
#'    |ibb           |character |Intentional bases on balls drawn by the batter. |
#'    |kl            |character |Strikeouts looking -- called third strikes, as opposed to swinging strikeouts. |
#'    |category      |character |Box-score section: `batting`, `pitching` or `fielding`. |
#'    |source        |character |How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
#'    |espn_game_id  |character |ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
#'    |game_key      |character |NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball_* tables. |
#'    |game_date     |character |Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
#'    |location      |character |Venue and city as stats.ncaa.org shows it. |
#'    |attendance    |integer   |Reported attendance. |
#'    |ip            |character |Innings pitched, in baseball notation (`6.1` is 6 1/3). |
#'    |er            |character |Earned runs allowed. |
#'    |so            |character |Strikeouts: the batter's strikeouts on the batting line, the pitcher's strikeouts recorded on the pitching line. |
#'    |bf            |character |Batters faced by the pitcher. |
#'    |2b_a          |character |Doubles allowed by the pitcher. |
#'    |3b_a          |character |Triples allowed by the pitcher. |
#'    |bk            |character |Balks charged to the pitcher. |
#'    |hr_a          |character |Home runs allowed by the pitcher. |
#'    |wp            |character |Wild pitches charged to the pitcher. |
#'    |hb            |character |Batters hit by a pitch from this pitcher. |
#'    |inh_run       |character |Inherited runners on base when this relief pitcher entered. |
#'    |inh_run_score |character |Inherited runners who subsequently scored. |
#'    |sha           |character |Sacrifice hits allowed by the pitcher. |
#'    |sfa           |character |Sacrifice flies allowed by the pitcher. |
#'    |tuer          |character |Team unearned runs scored while this pitcher was in the game. |
#'    |pickoffs      |character |Pickoffs. |
#'    |po            |character |Putouts recorded by the fielder. |
#'    |a             |character |Fielding assists credited to the player. |
#'    |tc            |character |Total chances for the fielder (putouts + assists + errors). |
#'    |e             |character |Errors charged to the fielder. |
#'    |ci            |character |Times the batter reached base on catcher's interference. |
#'    |pb            |character |Passed balls charged to the catcher. |
#'    |sba           |character |Stolen bases allowed while this catcher was behind the plate. |
#'    |csb           |character |Runners caught stealing while this catcher was behind the plate. |
#'    |idp           |character |Times the batter grounded into a double play. |
#'    |tp            |character |Triple plays the player took part in. |
#'    |sbapct        |character |Stolen-base success rate allowed by the catcher, as a PROPORTION on 0-1 (e.g. 0.625), not a percentage. |
#'    |season        |integer   |Season (calendar year). |
#'    |team          |character |School name as the box page writes it. |
#'    |player_id     |character |stats.ncaa.org id of the player that season, as in [load_ncaa_baseball_rosters()]. `NA` on a team's total row, where `name` is the school. |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_ncaa_baseball_player_stats(2020))
#' }
load_ncaa_baseball_player_stats <- function(seasons = most_recent_ncaa_baseball_season(), ...,
                                            dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "ncaa_baseball_player_stats", "ncaa_baseball_player_stats", 2012,
    "NCAA baseball player box scores from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    max_season = most_recent_ncaa_baseball_season())
}

#' @title
#' **Load NCAA baseball rosters from the SportsDataverse data repo**
#' @rdname load_ncaa_baseball_rosters
#' @description One row per player per team in a season, from the
#'   stats.ncaa.org team rosters, published per season to the
#'   `ncaa_baseball_rosters` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2011)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name        |types     |description |
#'    |:---------------|:---------|:-----------|
#'    |team_id         |character |stats.ncaa.org team id for the season. |
#'    |team_name       |character |Team name with mascot. |
#'    |player_id       |character |stats.ncaa.org player id. |
#'    |player_name     |character |Player name. |
#'    |jersey          |character |Jersey number. |
#'    |statcrew_jersey |character |StatCrew jersey number; present in the schema but entirely unpopulated in the published asset. |
#'    |player_class    |character |Class year as the feed reports it (Fr., So., Jr., Sr.); '---' when unreported. |
#'    |position        |character |Position the NCAA baseball feed reports for the player. |
#'    |height          |character |Height, feet-inches (e.g. `6-2`). |
#'    |weight          |integer   |Weight in pounds; `NA` when the roster omits it. |
#'    |hometown        |character |Hometown, `City, ST`. |
#'    |high_school     |character |High school. |
#'    |games_played    |integer   |Games played in the season. |
#'    |games_started   |integer   |Games started in the season. |
#'    |season          |integer   |Season (calendar year). |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_ncaa_baseball_rosters(2020))
#' }
load_ncaa_baseball_rosters <- function(seasons = most_recent_ncaa_baseball_season(), ...,
                                       dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "ncaa_baseball_rosters", "ncaa_baseball_rosters", 2011,
    "NCAA baseball rosters from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    max_season = most_recent_ncaa_baseball_season())
}

#' @title
#' **Load NCAA baseball situational stats from the SportsDataverse data repo**
#' @rdname load_ncaa_baseball_situational_stats
#' @description One row per player per box-score section of every NCAA
#'   Division I baseball game in a season, with the situational splits
#'   (runners on, with two outs, leading off and so on) from the stats.ncaa.org
#'   box scores, published per season to the `ncaa_baseball_situational_stats`
#'   release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2012)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name       |types     |description |
#'    |:--------------|:---------|:-----------|
#'    |contest_id     |character |stats.ncaa.org contest id of the game (the same value as `game_key`). |
#'    |team_seq       |integer   |Side indicator for the row: 0 and 1 distinguish the two teams in the contest. |
#'    |player         |character |Player name, `Last, First`. |
#'    |position       |character |Position the NCAA baseball feed reports for the player. |
#'    |with_runrs     |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- plate appearances with runners on base. |
#'    |hits_scorepos  |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- at-bats with runners in scoring position. |
#'    |vs_lhp         |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- batting against left-handed pitching. |
#'    |vs_rhp         |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- batting against right-handed pitching. |
#'    |leadoff_pct    |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- leadoff batters reaching base; despite the name it is a pair string, not a percentage. |
#'    |rbi3rd         |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- chances to drive in a runner from third. |
#'    |h_pinchit      |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- pinch-hitting appearances. |
#'    |adv_ops        |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- advancing-opportunity situations. |
#'    |with_2_outs    |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- plate appearances with two outs. |
#'    |with_runrs2    |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- secondary runners-on split emitted by the feed. |
#'    |with_scorepos2 |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- secondary runners-in-scoring-position split emitted by the feed. |
#'    |bases_empty    |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- plate appearances with the bases empty. |
#'    |bases_loaded   |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- plate appearances with the bases loaded. |
#'    |category       |character |Box-score section: `batting`, `pitching` or `fielding`. |
#'    |source         |character |How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
#'    |espn_game_id   |character |ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
#'    |game_key       |character |NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball_* tables. |
#'    |game_date      |character |Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
#'    |location       |character |Venue and city as stats.ncaa.org shows it. |
#'    |attendance     |integer   |Reported attendance. |
#'    |runners        |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- plate appearances with runners on base. |
#'    |vs_lhb         |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- pitching against left-handed batters. |
#'    |with_2outs     |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- two-out split under the feed's second, unpunctuated key (distinct column from with_2_outs). |
#'    |emtpy          |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- bases-empty split under the upstream feed's misspelled key ('emtpy', sic). |
#'    |with_scorepos  |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- plate appearances with runners in scoring position. |
#'    |with_runners2  |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- secondary runners-on split emitted by the feed alongside with_runrs2. |
#'    |vs_rhb         |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- pitching against right-handed batters. |
#'    |field_pct      |character |Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate -- fielding chances handled cleanly; despite the name it is a pair string, not a fielding percentage. |
#'    |season         |integer   |Season (calendar year). |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_ncaa_baseball_situational_stats(2020))
#' }
load_ncaa_baseball_situational_stats <- function(seasons = most_recent_ncaa_baseball_season(), ...,
                                                 dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "ncaa_baseball_situational_stats", "ncaa_baseball_situational_stats", 2012,
    "NCAA baseball situational stats from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    max_season = most_recent_ncaa_baseball_season())
}

#' @title
#' **Load NCAA baseball team box scores from the SportsDataverse data repo**
#' @rdname load_ncaa_baseball_team_stats
#' @description The team box score of every NCAA baseball game in
#'   a season in long form: one row per game, stat and period (the game total
#'   and each inning), with the away and home values side by side, from the
#'   stats.ncaa.org box scores, published per season to the
#'   `ncaa_baseball_team_stats` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   A season is several million rows; filter on `period == "total"` for the
#'   game totals.
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2012)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name     |types     |description |
#'    |:------------|:---------|:-----------|
#'    |contest_id   |character |stats.ncaa.org contest id of the game (the same value as `game_key`). |
#'    |category     |character |Box-score section; `NA` in the current release. |
#'    |stat         |character |Stat abbreviation as stats.ncaa.org shows it (e.g. `R`, `H`, `AB`, `IP`). |
#'    |period       |character |`total` for the game, or the inning (`1st Inning`, `2nd Inning`, ...). |
#'    |away_team    |character |Away team name as stats.ncaa.org shows it. |
#'    |away_value   |character |Away team's value for the stat named by the row, as a string (the table is long/tidy, one stat per row). |
#'    |home_team    |character |Home team name as stats.ncaa.org shows it. |
#'    |home_value   |character |Home team's value for the stat named by the row, as a string (the table is long/tidy, one stat per row). |
#'    |source       |character |How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
#'    |espn_game_id |character |ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
#'    |game_key     |character |NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball_* tables. |
#'    |game_date    |character |Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
#'    |location     |character |Venue and city as stats.ncaa.org shows it. |
#'    |attendance   |integer   |Reported attendance. |
#'    |season       |integer   |Season (calendar year). |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_ncaa_baseball_team_stats(2020))
#' }
load_ncaa_baseball_team_stats <- function(seasons = most_recent_ncaa_baseball_season(), ...,
                                          dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "ncaa_baseball_team_stats", "ncaa_baseball_team_stats", 2012,
    "NCAA baseball team box scores from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    max_season = most_recent_ncaa_baseball_season())
}
