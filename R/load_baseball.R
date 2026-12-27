#' @rdname load_baseball
#' @name load_baseball
#' @aliases load_baseball load_data baseballr_data
#' @title
#' **baseballr Data Loader Overview**
#' @description
#'
#' * `load_umpire_ids()`: Load every MLB game's umpires and their MLBAM ids, 1988 onward.
#' * `load_game_info_sup()`: Download a data frame of supplemental data about MLB games since 2008.
#' * `load_ncaa_baseball_pbp()`: Load cleaned NCAA baseball play-by-play data from the baseballr data repo.
#' * `load_ncaa_baseball_schedule()`: Load cleaned NCAA baseball schedule from the baseballr data repo.
#' * `load_ncaa_baseball_season_ids()`: Load cleaned NCAA men's college baseball season IDs from the baseballr data repo.
#' * `load_ncaa_baseball_teams()`: Load cleaned NCAA men's college baseball teams from the baseballr data repo.
#' * `load_ncaa_baseball_games()`, `load_ncaa_baseball_linescore()`,
#'   `load_ncaa_baseball_player_stats()`, `load_ncaa_baseball_rosters()`,
#'   `load_ncaa_baseball_situational_stats()`, `load_ncaa_baseball_team_stats()`:
#'   NCAA baseball games, line scores, box scores and rosters by season.
#' * `load_mlb_pbp()`, `load_mlb_pitches()`, `load_mlb_runners()`,
#'   `load_mlb_schedule()`, `load_mlb_statcast()`: MLB play-by-play (plate
#'   appearances, pitches, runner movements), schedules and Statcast pitches
#'   by season.
#' * `load_mlb_team_aliases()`: every other source's ids and names for each
#'   MLB team, keyed on the ESPN team id.
#' * `load_lahman()`: any table of the Lahman Baseball Database, 1871 to 2025.
#' * `load_mlb_retrosheet()`: Retrosheet's games, box scores and play-by-play.
#' * `load_mlb_savant_leaderboard()`: any of 36 Baseball Savant leaderboards by
#'   season.
#' * `load_mlb_team_ids()`: the ids each data source uses for a team, by season
#'   since 1871.
#' * `load_mlb_leverage_index()`, `load_mlb_oaa_direction()` and the other
#'   pre-computed model tables in [mlb_model_loaders].
#'
#' @details
#' ## **baseballr Data**
#'
#' These functions load cleaned MLB and NCAA baseball data from the baseballr data repository.
#'
#' @family baseballr Data
NULL
