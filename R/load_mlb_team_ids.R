# Lahman franchise id -> c(MLB Stats API id, ESPN id) of today's club.
.mlb_franchise_ids <- list(
  ANA = c(108L, 3L), ARI = c(109L, 29L), ATL = c(144L, 15L), BAL = c(110L, 1L),
  BOS = c(111L, 2L), CHC = c(112L, 16L), CHW = c(145L, 4L), CIN = c(113L, 17L),
  CLE = c(114L, 5L), COL = c(115L, 27L), DET = c(116L, 6L), FLA = c(146L, 28L),
  HOU = c(117L, 18L), KCR = c(118L, 7L), LAD = c(119L, 19L), MIL = c(158L, 8L),
  MIN = c(142L, 9L), NYM = c(121L, 21L), NYY = c(147L, 10L), OAK = c(133L, 11L),
  PHI = c(143L, 22L), PIT = c(134L, 23L), SDP = c(135L, 25L), SEA = c(136L, 12L),
  SFG = c(137L, 26L), STL = c(138L, 24L), TBD = c(139L, 30L), TEX = c(140L, 13L),
  TOR = c(141L, 14L), WSN = c(120L, 20L)
)

#' @title
#' **Load every major league team's id in each source**
#' @rdname load_mlb_team_ids
#' @description One row per team and season since 1871, with the ids that the
#'   Lahman Baseball Database, Baseball-Reference, Retrosheet, MLB and ESPN use
#'   for the team. It is built from the `teams` table of [load_lahman()], so it
#'   needs the \pkg{arrow} package.
#' @details
#' `mlb_team_id` and `espn_team_id` belong to the club the franchise is today:
#' the 1957 Brooklyn Dodgers carry the ids of the Los Angeles Dodgers. They are
#' `NA` for a franchise that folded.
#'
#' `year_id` and `team_id` join onto the tables of [load_lahman()], and
#' `team_id_retro` onto those of [load_mlb_retrosheet()].
#'
#' `lg_id` is the text `"NA"` for the National Association (1871 to 1875). That
#' is a league, not a missing value.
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
#' @param seasons A vector of 4-digit years to keep. `NULL` (the default) and
#'   `TRUE` keep every season.
#' @param league The league or leagues to keep, as Lahman writes them: `"AL"`,
#'   `"NL"`, or an older or Negro League such as `"FL"` or `"NNL"`. `NULL` (the
#'   default) keeps every league.
#' @param ... These dots are for future extensions and must be empty.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `baseballr_data` tibble, or `NULL`, invisibly, when the rows were
#'   written to `dbConnection`. If the file cannot be read, a warning gives the
#'   reason and the tibble is empty.
#'
#'    |col_name      |types     |description                                                    |
#'    |:-------------|:---------|:--------------------------------------------------------------|
#'    |year_id       |integer   |Season (year).                                                 |
#'    |lg_id         |character |League.                                                        |
#'    |team_id       |character |Lahman team id that season.                                    |
#'    |franch_id     |character |Lahman franchise id, the same through moves and renames.       |
#'    |name          |character |Team name that season.                                         |
#'    |team_id_br    |character |Team id Baseball-Reference uses.                               |
#'    |team_id_retro |character |Team id Retrosheet uses.                                       |
#'    |mlb_team_id   |integer   |MLB Stats API and Statcast id of the club the franchise is now.|
#'    |espn_team_id  |integer   |ESPN id of the club the franchise is now.                      |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_team_ids(2025))
#' }
load_mlb_team_ids <- function(seasons = NULL, league = NULL, ...,
                              dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  if (isTRUE(seasons)) seasons <- NULL
  if (!is.null(seasons) && !is.numeric(seasons)) {
    cli::cli_abort("{.arg seasons} must be a vector of years, {.code TRUE} or {.code NULL}.")
  }
  if (!is.null(league) && !is.character(league)) {
    cli::cli_abort("{.arg league} must be a league id such as {.val AL}, or {.code NULL}.")
  }
  teams <- as.data.frame(load_lahman("teams"))
  if (nrow(teams) == 0L) {
    # A failed read has no columns.
    teams <- data.frame(
      year_id = integer(), lg_id = character(), team_id = character(),
      franch_id = character(), name = character(), team_id_br = character(),
      team_id_retro = character()
    )
  }
  out <- teams[c(
    "year_id", "lg_id", "team_id", "franch_id", "name", "team_id_br", "team_id_retro"
  )]
  today <- match(out$franch_id, names(.mlb_franchise_ids))
  out$mlb_team_id <- vapply(.mlb_franchise_ids, `[`, integer(1), 1L, USE.NAMES = FALSE)[today]
  out$espn_team_id <- vapply(.mlb_franchise_ids, `[`, integer(1), 2L, USE.NAMES = FALSE)[today]
  if (!is.null(seasons)) out <- out[out$year_id %in% seasons, , drop = FALSE]
  if (!is.null(league)) out <- out[out$lg_id %in% toupper(league), , drop = FALSE]

  if (!is.null(dbConnection) && !is.null(tablename)) {
    if (nrow(out) > 0L) DBI::dbWriteTable(dbConnection, tablename, out, append = TRUE)
    return(invisible(NULL))
  }
  make_baseballr_data(
    out, "MLB team ids, from the Lahman Baseball Database (SABR, CC BY-SA 3.0)",
    Sys.time()
  )
}
