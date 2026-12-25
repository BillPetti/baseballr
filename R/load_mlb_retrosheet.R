# Loader for Retrosheet's files, published to the sportsdataverse-data release
# tag mlb_retrosheet: one parquet file per table, or per table and season for
# the five largest. sportsdataverse-py's load_mlb_retrosheet_*() functions read
# the same files.

# Tables that are one file, and the column that holds the season (NA: none).
.retrosheet_tables <- c(
  game_logs = "season", games = "season", schedules = "season",
  subsets = "season", players = "season", rosters = "season",
  coaches = "year", managers = NA, umpires = NA, people = NA, relatives = NA,
  teams = NA, ballparks = NA, transactions = NA, ejections = NA,
  discrepancies = "year"
)

# Tables that are one file a season. Retrosheet has no box scores for 1876 to
# 1894, and no plays before 1900 or for 1901, 1902 and 1904.
.retrosheet_season_tables <- c("batting", "pitching", "fielding", "team_stats", "plays")

#' @keywords internal
#' @noRd
.retrosheet_seasons <- function(table) {
  last <- as.integer(most_recent_mlb_season())
  if (table == "plays") {
    return(setdiff(1900L:last, c(1901L, 1902L, 1904L)))
  }
  c(1871L:1875L, 1895L:last)
}

#' @title
#' **Load a Retrosheet table**
#' @rdname load_mlb_retrosheet
#' @description Game logs, box scores, play-by-play, rosters, schedules and
#'   reference tables from [Retrosheet](https://www.retrosheet.org), for major
#'   league games since 1871, the Negro Leagues included. It reads the
#'   [`mlb_retrosheet`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/mlb_retrosheet)
#'   release of sportsdataverse-data. Needs the \pkg{arrow} package.
#'
#'   *The information used here was obtained free of charge from and is
#'   copyrighted by Retrosheet. Interested parties may contact Retrosheet at
#'   "www.retrosheet.org".* Retrosheet asks that this notice appear prominently
#'   on anything you build from its data.
#' @details
#' ## Tables
#'
#' These come one file a season, so `seasons` is required:
#'
#' |table        |one row per                                                                          |
#' |:------------|:------------------------------------------------------------------------------------|
#' |`batting`    |player, team and game, 1871 to 1875 and 1895 on.                                     |
#' |`pitching`   |pitcher, team and game, for the same seasons.                                        |
#' |`fielding`   |player, team, game and position, for the same seasons.                               |
#' |`team_stats` |team and game, with the line score and starting lineup, for the same seasons.        |
#' |`plays`      |play, 1900, 1903 and 1905 on. About 200,000 rows for a recent season.                |
#'
#' These are one file each. `seasons` filters the ones marked with a season
#' column, and is an error for the others:
#'
#' |table           |season column |one row per                                                          |
#' |:---------------|:-------------|:--------------------------------------------------------------------|
#' |`game_logs`     |`season`      |game, 1871 on, with team totals, lineups and umpires.                |
#' |`games`         |`season`      |game, 1871 to 1875 and 1895 on, with weather and game conditions.    |
#' |`schedules`     |`season`      |scheduled game, 1877 on, postponed games included.                   |
#' |`subsets`       |`season`      |game in a named set, such as `nohitters` or `postseason`.            |
#' |`players`       |`season`      |player, team and season, with games at each position.                |
#' |`rosters`       |`season`      |player on a team's roster, 1871 on.                                  |
#' |`coaches`       |`year`        |coach, team and season, 1900 on.                                     |
#' |`discrepancies` |`year`        |difference between Retrosheet's totals and the official ones.        |
#' |`managers`      |              |manager.                                                             |
#' |`umpires`       |              |umpire.                                                              |
#' |`people`        |              |person: names, birth, death, size, hands and career dates.           |
#' |`relatives`     |              |pair of related people.                                              |
#' |`teams`         |              |team, with its first and last season.                                |
#' |`ballparks`     |              |ballpark.                                                            |
#' |`transactions`  |              |player in a trade, sale, signing or release, up to February 2022.    |
#' |`ejections`     |              |ejection.                                                            |
#'
#' ## Working with the tables
#'
#' * `game_logs` is the only table with results from 1876 to 1894. Its `kind`
#'   column separates the regular season from All-Star and postseason games.
#' * `batting`, `pitching`, `fielding` and `team_stats` can hold a second
#'   account of the same game. Keep `stattype == "value"` before adding
#'   anything up.
#' * `NA` in a statistic means it is unknown, not zero.
#' * Every season of `plays` is more than most computers can hold at once. Give
#'   `dbConnection` and `tablename` to write them to a database a season at a time.
#' * A player on an All-Star roster (`ALS`, `NLS`) is also on their own team's
#'   in `rosters`.
#' * Person ids are Retrosheet's. [chadwick_player_lu()] has them as
#'   `key_retro` beside MLB's, and `people` of [load_lahman()] as `retro_id`.
#'
#' @param table Name of the table, one of those listed under *Tables* below,
#'   e.g. `"game_logs"`.
#' @param seasons A vector of 4-digit years, or `TRUE` for every season.
#'   Required for `"batting"`, `"pitching"`, `"fielding"`, `"team_stats"` and
#'   `"plays"`. For the other tables `NULL` (the default) keeps every row.
#' @param ... These dots are for future extensions and must be empty.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `baseballr_data` tibble with the rows of the table, or `NULL`,
#'   invisibly, when the rows were written to `dbConnection`. If a file cannot
#'   be read, a warning gives the reason and its rows are missing.
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_retrosheet("batting", seasons = 2024))
#'   try(load_mlb_retrosheet("ejections"))
#' }
load_mlb_retrosheet <- function(table, seasons = NULL, ..., dbConnection = NULL,
                                tablename = NULL) {
  rlang::check_required(table)
  rlang::check_dots_empty()
  table <- rlang::arg_match(table, c(.retrosheet_season_tables, names(.retrosheet_tables)))
  by_season <- table %in% .retrosheet_season_tables
  if (!is.null(seasons) && !isTRUE(seasons) &&
      (!is.numeric(seasons) || length(seasons) == 0L || anyNA(seasons))) {
    cli::cli_abort("{.arg seasons} must be a vector of years, {.code TRUE} or {.code NULL}.")
  }
  if (by_season) {
    if (is.null(seasons)) {
      cli::cli_abort(c(
        "{.arg seasons} is required for {.val {table}}, which is one file a season.",
        "i" = "Name the seasons, or use {.code TRUE} for all of them."
      ))
    }
    published <- .retrosheet_seasons(table)
    if (isTRUE(seasons)) seasons <- published
    seasons <- unique(seasons)
    absent <- setdiff(seasons, published)
    if (length(absent) > 0L) {
      cli::cli_abort("Retrosheet has no {.val {table}} table for {absent}.")
    }
    files <- paste0(table, "_", seasons)
  } else {
    column <- .retrosheet_tables[[table]]
    if (isTRUE(seasons)) seasons <- NULL
    if (!is.null(seasons) && is.na(column)) {
      cli::cli_abort("{.val {table}} has no season column, so leave {.arg seasons} out.")
    }
    files <- table
  }
  rlang::check_installed("arrow", reason = "to read the Retrosheet tables, which are parquet files.")

  in_db <- !is.null(dbConnection) && !is.null(tablename)
  out <- lapply(files, function(file) {
    x <- .read_release_asset(
      paste0(
        "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
        "mlb_retrosheet/retrosheet_", file, ".parquet"
      ),
      .read_parquet_url
    )
    if (inherits(x, "try-error")) return(data.frame())
    if (!by_season && !is.null(seasons)) {
      empty <- setdiff(seasons, x[[column]])
      if (length(empty) > 0L) {
        cli::cli_warn("The Retrosheet {.val {table}} table has no rows for {empty}.")
      }
      x <- x[x[[column]] %in% seasons, , drop = FALSE]
    }
    if (!in_db) return(x)
    # one season at a time: every season of the plays does not fit in memory
    if (nrow(x) > 0L) DBI::dbWriteTable(dbConnection, tablename, x, append = TRUE)
    NULL
  })
  if (in_db) return(invisible(NULL))

  data.table::rbindlist(out, use.names = TRUE, fill = TRUE) |>
    make_baseballr_data(
      paste(
        "Retrosheet data (copyrighted by Retrosheet, www.retrosheet.org) from",
        "the SportsDataverse data repo"
      ),
      Sys.time()
    )
}
