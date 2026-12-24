# Loaders for the Baseball Savant leaderboards, published one file per board and
# season to the sportsdataverse-data release tags mlb_savant_<board>.

# Board name -> first season on its release.
.mlb_savant_boards <- c(
  active_spin = 2017L, arm_angles = 2020L, arm_strength = 2020L,
  baserunning = 2016L, baserunning_run_value = 2016L,
  basestealing_run_value = 2016L, bat_tracking = 2023L, batted_ball = 2015L,
  catch_probability = 2016L, catcher_blocking = 2018L, catcher_framing = 2018L,
  catcher_stance = 2020L, catcher_throwing = 2016L,
  exit_velocity_barrels = 2015L, expected_stats = 2015L,
  fielding_run_value = 2016L, home_runs = 2019L,
  outfield_directional_oaa = 2016L, outfield_jump = 2016L,
  outs_above_average = 2016L, park_factors = 2015L,
  percentile_rankings = 2015L, pitch_arsenal_stats = 2019L,
  pitch_arsenals = 2008L, pitch_movement = 2017L, pitch_tempo = 2010L,
  pitcher_running_game = 2016L, poptime = 2015L, running_splits = 2015L,
  spin_direction = 2020L, sprint_speed = 2015L, swing_path = 2023L,
  swing_take = 2008L, swing_timing = 2023L, timer_infractions = 2023L,
  year_to_year = 2017L
)

#' @title
#' **Load a Baseball Savant leaderboard, season by season**
#' @rdname load_mlb_savant_leaderboard
#' @description Loads one of 36 Baseball Savant leaderboards for one or more
#' seasons from the SportsDataverse data repository. The files are updated
#' during the season. For a query of your own (another minimum, a date range),
#' the live functions such as [statcast_leaderboards()] ask Baseball Savant
#' directly.
#' @param board (character) The leaderboard to load. See *Boards* below.
#' @param seasons A vector of 4-digit years, `TRUE` for every season of the
#'   board, or (the default) the most recent season.
#' @param ... These dots are for future extensions and must be empty.
#' @param dbConnection A `DBIConnection` object, as returned by
#'   [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `baseballr_data` tibble (or, when `dbConnection` and `tablename`
#'   are given, `NULL` after writing the table), with `season`, `variant` and
#'   then Baseball Savant's own columns for that board in snake case.
#'
#'    |col_name |types     |description                                                                                       |
#'    |:--------|:---------|:-------------------------------------------------------------------------------------------------|
#'    |season   |integer   |Season (year).                                                                                    |
#'    |variant  |character |Which view of the board the row comes from, in Baseball Savant's own words (see *Details*).         |
#'
#' @details
#' ## Boards
#'
#' |`board`                    |first season |
#' |:--------------------------|:------------|
#' |`active_spin`              |2017         |
#' |`arm_angles`               |2020         |
#' |`arm_strength`             |2020         |
#' |`baserunning`              |2016         |
#' |`baserunning_run_value`    |2016         |
#' |`basestealing_run_value`   |2016         |
#' |`bat_tracking`             |2023         |
#' |`batted_ball`              |2015         |
#' |`catch_probability`        |2016         |
#' |`catcher_blocking`         |2018         |
#' |`catcher_framing`          |2018         |
#' |`catcher_stance`           |2020         |
#' |`catcher_throwing`         |2016         |
#' |`exit_velocity_barrels`    |2015         |
#' |`expected_stats`           |2015         |
#' |`fielding_run_value`       |2016         |
#' |`home_runs`                |2019         |
#' |`outfield_directional_oaa` |2016         |
#' |`outfield_jump`            |2016         |
#' |`outs_above_average`       |2016         |
#' |`park_factors`             |2015         |
#' |`percentile_rankings`      |2015         |
#' |`pitch_arsenal_stats`      |2019         |
#' |`pitch_arsenals`           |2008         |
#' |`pitch_movement`           |2017         |
#' |`pitch_tempo`              |2010         |
#' |`pitcher_running_game`     |2016         |
#' |`poptime`                  |2015         |
#' |`running_splits`           |2015         |
#' |`spin_direction`           |2020         |
#' |`sprint_speed`             |2015         |
#' |`swing_path`               |2023         |
#' |`swing_take`               |2008         |
#' |`swing_timing`             |2023         |
#' |`timer_infractions`        |2023         |
#' |`year_to_year`             |2017         |
#'
#' ## Before counting rows
#'
#' * Many boards hold more than one `variant` a season, so a player can have
#'   more than one row. Filter to one `variant` before counting players or
#'   adding up a column.
#' * `outs_above_average` has one variant per position beside `"all"`, and some
#'   players appear only under a position.
#' * `swing_take` holds only the 300 players with the most pitches in each
#'   variant and season.
#' * `home_runs` counts the postseason.
#' * `park_factors` covers the three years that end in `season`.
#' * The names in `variant` are Baseball Savant's own and differ by board:
#'   `"batter"`, `"Batter"` and `"Bat"` all occur.
#' * `year_to_year` repeats earlier seasons in every file, so load one season
#'   at a time. It has no file for the newest season until the next one starts.
#'
#' @seealso [statcast_spin_direction_comparison()], which is built from the
#'   `spin_direction` board.
#' @export
#' @examples \donttest{
#'   try(load_mlb_savant_leaderboard("expected_stats", seasons = 2025))
#' }
load_mlb_savant_leaderboard <- function(board,
                                        seasons = most_recent_mlb_season(), ...,
                                        dbConnection = NULL, tablename = NULL) {
  rlang::check_required(board)
  rlang::check_dots_empty()
  board <- rlang::arg_match(board, names(.mlb_savant_boards))
  tag <- paste0("mlb_savant_", board)
  .mlb_model_release_loader(
    seasons, tag, tag, .mlb_savant_boards[[board]],
    paste0(
      "MLB Baseball Savant ", board,
      " leaderboard from sportsdataverse data repository"
    ),
    dbConnection = dbConnection, tablename = tablename
  )
}
