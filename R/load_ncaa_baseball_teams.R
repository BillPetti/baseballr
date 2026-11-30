#' @rdname load_ncaa_baseball_teams
#' @title **Load cleaned NCAA men's college baseball teams from the baseballr data repo**
#' @description Loads NCAA baseball teams, either into memory or into a
#'   database through the forwarded arguments. It has two modes:
#'
#' * `seasons = NULL` (the default): the all-years team lookup from the
#'   baseballr-data repository (`ncaa/teams_info/ncaa_team_lookup.rds`), one
#'   row per team per year with its stats.ncaa.org season ids, conference and
#'   division. This is what the loader always returned.
#' * `seasons` given: one row per team per season from the per-season
#'   `ncaa_baseball_teams` release on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases),
#'   the same files sportsdataverse-py's `load_ncaa_baseball_teams()` reads.
#'
#' @param seasons `NULL` for the all-years lookup, or a vector of 4-digit
#'   seasons (or `TRUE` for every published season) to read the per-season
#'   release. (Min: 2011)
#' @param ... Additional arguments passed to an underlying function that writes
#' the season data into a database.
#' @param dbConnection A `DBIConnection` object, as returned by
#' [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `baseballr_data` tibble. With `seasons = NULL`:
#'
#'    |col_name       |types     |description |
#'    |:--------------|:---------|:-----------|
#'    |team_id        |numeric   |stats.ncaa.org team (school) id. |
#'    |team_name      |character |Team name. |
#'    |team_url       |character |stats.ncaa.org team page path for the season. |
#'    |conference_id  |numeric   |stats.ncaa.org conference id. |
#'    |conference     |character |Conference name. |
#'    |division       |numeric   |NCAA division (1, 2 or 3). |
#'    |year           |numeric   |Season. |
#'    |season_id      |numeric   |stats.ncaa.org season id. |
#'    |season_team_id |numeric   |stats.ncaa.org team id for that season. |
#'
#'   With `seasons` given:
#'
#'    |col_name  |types     |description |
#'    |:---------|:---------|:-----------|
#'    |team_id   |character |stats.ncaa.org team id for that season (the lookup's `season_team_id`), as a string. |
#'    |team_name |character |Team name. |
#'    |division  |integer   |NCAA division (1, 2 or 3). |
#'    |season    |integer   |Season. |
#'
#' @export
#' @examples \donttest{
#'   try(load_ncaa_baseball_teams())
#'   try(load_ncaa_baseball_teams(seasons = 2024))
#' }
load_ncaa_baseball_teams <- function(seasons = NULL, ...,
                              dbConnection = NULL, tablename = NULL) {
  if (!is.null(seasons)) {
    return(.mlb_model_release_loader(seasons, "ncaa_baseball_teams", "ncaa_baseball_teams", 2011,
      "NCAA baseball teams from the SportsDataverse data repo",
      dbConnection = dbConnection, tablename = tablename,
      max_season = most_recent_ncaa_baseball_season()))
  }
  old <- options(list(stringsAsFactors = FALSE, scipen = 999))
  on.exit(options(old))
  dots <- rlang::dots_list(...)

  loader <- rds_from_url

  if (!is.null(dbConnection) && !is.null(tablename)) in_db <- TRUE else in_db <- FALSE

  urls <- paste0("https://raw.githubusercontent.com/sportsdataverse/baseballr-data/main/ncaa/teams_info/ncaa_team_lookup.rds")

  p <- NULL

  out <- lapply(urls, progressively(loader, p))
  out <- rbindlist_with_attrs(out)
  if (in_db) {
    DBI::dbWriteTable(dbConnection, tablename, out, append = TRUE)
    out <- NULL
  } else {
    class(out) <- c("baseballr_data","tbl_df","tbl","data.frame")
  }
  out
}
