# Loader for the Lahman Baseball Database, published as one parquet file per
# table to the sportsdataverse-data release tag mlb_lahman. sportsdataverse-py's
# load_mlb_lahman_*() functions read the same files. The release has no .rds or
# .csv, so this is the one loader that needs the arrow package (in Suggests).

.lahman_tables <- c(
  "people", "teams", "teams_franchises", "teams_half", "parks", "home_games",
  "batting", "pitching", "fielding", "fielding_of", "fielding_of_split",
  "appearances", "managers", "managers_half",
  "batting_post", "pitching_post", "fielding_post", "series_post",
  "all_star", "awards_players", "awards_managers", "awards_share_players",
  "awards_share_managers", "hall_of_fame",
  "college_playing", "schools", "salaries"
)

# Read a parquet file from a url into a data frame. The columns are made plain
# R vectors, not arrow ALTREP ones: a saved .rds of those cannot be read back
# without arrow.
#' @keywords internal
#' @noRd
.read_parquet_url <- function(url) {
  con <- url(url, "rb")
  on.exit(close(con))
  chunks <- list()
  repeat {
    chunk <- readBin(con, "raw", n = 2^20)
    if (length(chunk) == 0L) break
    chunks[[length(chunks) + 1L]] <- chunk
  }
  .parquet_to_frame(do.call(c, chunks))
}

.parquet_to_frame <- function(bytes) {
  old <- options(arrow.use_altrep = FALSE)
  on.exit(options(old), add = TRUE)
  as.data.frame(arrow::read_parquet(bytes))
}

#' @title
#' **Load a table of the Lahman Baseball Database**
#' @rdname load_lahman
#' @description One table of the Lahman Baseball Database, 2025 edition: season
#'   batting, pitching and fielding for every major league player from 1871 to
#'   2025, with teams, managers, ballparks, awards, Hall of Fame voting and
#'   postseason totals. The Negro Leagues are included. It reads the
#'   [`mlb_lahman`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/mlb_lahman)
#'   release of sportsdataverse-data, one file per table with every season in
#'   it. sportsdataverse-py's `load_mlb_lahman_*()` functions read the same
#'   files. Needs the \pkg{arrow} package.
#' @details
#' ## Tables
#'
#' |table                   |one row per                                                                 |
#' |:-----------------------|:---------------------------------------------------------------------------|
#' |`people`                |person: names, birth, death, size, hands, career dates and ids.             |
#' |`teams`                 |team and season: standings, team totals, attendance and park factors.       |
#' |`teams_franchises`      |franchise.                                                                  |
#' |`teams_half`            |team and half of a split season, 1892 to 1981.                              |
#' |`parks`                 |ballpark.                                                                   |
#' |`home_games`            |team, season and ballpark: home games played there. No Negro Leagues.       |
#' |`batting`               |player, season and stint with a team.                                       |
#' |`pitching`              |pitcher, season and stint with a team.                                      |
#' |`fielding`              |player, season, stint and position; the outfield is one position, `OF`.     |
#' |`fielding_of`           |player, season and stint: games at each outfield position, 1871 to 1955.    |
#' |`fielding_of_split`     |player, season, stint and outfield position, where it is known.             |
#' |`appearances`           |player, season and team: games at each position.                            |
#' |`managers`              |manager, team and season, in order of service.                              |
#' |`managers_half`         |manager, team and half of a split season, 1892 to 1981.                     |
#' |`batting_post`          |player, team and postseason round, 1884 on.                                 |
#' |`pitching_post`         |pitcher, team and postseason round, 1884 on.                                |
#' |`fielding_post`         |player, team, postseason round and position, 1903 on.                       |
#' |`series_post`           |postseason series, 1884 on.                                                 |
#' |`all_star`              |player and All-Star game, 1933 on, Negro League games included.             |
#' |`awards_players`        |award won by a player.                                                      |
#' |`awards_managers`       |award won by a manager.                                                     |
#' |`awards_share_players`  |candidate in the voting for a player award.                                 |
#' |`awards_share_managers` |candidate in the voting for a manager award.                                |
#' |`hall_of_fame`          |candidate and Hall of Fame ballot, 1936 on.                                 |
#' |`college_playing`       |player, college and season. The source stopped in 2014.                     |
#' |`schools`               |college.                                                                    |
#' |`salaries`              |player, team and season, 1985 to 2016, where the source stopped.            |
#'
#' ## Working with the tables
#'
#' * Column names are snake_case versions of Lahman's: `playerID` is
#'   `player_id`, `yearID` is `year_id`, `2B` and `3B` are `doubles` and
#'   `triples`.
#' * `player_id` joins the tables to each other. For MLB player ids, join
#'   `retro_id` in `people` to `key_retro` in [chadwick_player_lu()].
#' * A player traded in the middle of a season has one row per stint, so sum the
#'   stints for season totals.
#' * `lg_id` is the text `"NA"` for the National Association (1871 to 1875).
#'   That is a league, not a missing value.
#' * `NA` in a statistic means it is unknown or was not kept that season.
#'
#' ## License
#'
#' The Lahman Baseball Database is copyright 1996-2025 by SABR, via generous
#' donation from Sean Lahman, and licensed under a [Creative Commons
#' Attribution-ShareAlike 3.0 Unported
#' License](https://creativecommons.org/licenses/by-sa/3.0/). Source:
#' <https://sabr.org/lahman-database/>. Credit SABR when you use it, and share
#' anything you adapt from the data under the same license. The package's own
#' license does not cover this data.
#' @param table Name of the table, one of those listed under *Tables* below,
#'   e.g. `"batting"`.
#' @param ... These dots are for future extensions and must be empty.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `baseballr_data` tibble with every row of the table, or `NULL`,
#'   invisibly, when the rows were written to `dbConnection`. If the file cannot
#'   be read, a warning gives the reason and the tibble is empty.
#' @export
#' @examples
#' \donttest{
#'   try(load_lahman("batting"))
#' }
load_lahman <- function(table, ..., dbConnection = NULL, tablename = NULL) {
  rlang::check_required(table)
  rlang::check_dots_empty()
  table <- rlang::arg_match(table, .lahman_tables)
  rlang::check_installed("arrow", reason = "to read the Lahman tables, which are parquet files.")

  out <- .read_release_asset(
    paste0(
      "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
      "mlb_lahman/", table, ".parquet"
    ),
    .read_parquet_url
  )
  if (inherits(out, "try-error")) out <- data.frame()

  if (!is.null(dbConnection) && !is.null(tablename)) {
    if (nrow(out) > 0L) DBI::dbWriteTable(dbConnection, tablename, out, append = TRUE)
    return(invisible(NULL))
  }
  make_baseballr_data(
    out, "Lahman Baseball Database (SABR, CC BY-SA 3.0) from the SportsDataverse data repo",
    Sys.time()
  )
}
