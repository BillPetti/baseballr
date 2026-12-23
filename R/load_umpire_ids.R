# Position codes load_umpire_ids() has always returned, keyed by the names MLB
# uses in the mlb_officials release.
.umpire_position_codes <- c(
  "Home Plate" = "HP", "First Base" = "1B", "Second Base" = "2B",
  "Third Base" = "3B", "Left Field" = "LF", "Right Field" = "RF"
)

# mlb_officials columns -> the five columns load_umpire_ids() has always
# returned (same names, types and position codes), then season and game_type.
# A position MLB adds later keeps its own name rather than turning into NA.
#' @keywords internal
#' @noRd
.umpire_ids_from_officials <- function(officials) {
  if (nrow(officials) == 0L) {
    return(data.table::data.table(
      id = integer(), position = character(), name = character(),
      game_pk = integer(), game_date = data.table::as.IDate(character()),
      season = integer(), game_type = character()
    ))
  }
  # a renamed column would otherwise empty the result without a word
  needed <- c("official_id", "official_position", "official_name", "game_pk",
              "game_date", "season", "game_type")
  missing <- setdiff(needed, names(officials))
  if (length(missing) > 0L) {
    cli::cli_abort("The {.val mlb_officials} release no longer has {.val {missing}}.")
  }
  position <- unname(.umpire_position_codes[officials$official_position])
  position <- ifelse(is.na(position), officials$official_position, position)
  out <- data.table::data.table(
    id = as.integer(officials$official_id),
    position = position,
    name = officials$official_name,
    game_pk = as.integer(officials$game_pk),
    game_date = data.table::as.IDate(officials$game_date),
    season = as.integer(officials$season),
    game_type = officials$game_type
  )
  # newest game first; order() is stable, so a crew stays home plate first
  out[order(-as.integer(out$game_date), out$game_pk), ]
}

#' @rdname load_umpire_ids
#' @title **Load every MLB game's umpires and their MLBAM ids**
#' @description Who umpired each MLB game, and at which position: one row per
#' umpire per game, for regular-season and postseason games. It reads the
#' `mlb_officials` release of sportsdataverse-data, which is updated through
#' the season. sportsdataverse-py's `load_mlb_officials()` reads the same
#' files.
#' @details
#' * Join on `id`, not `name`: MLB sometimes changes how it spells a name.
#' * `game_date` is the official date of the game. To add the home-plate umpire
#'   to Statcast pitches, whose own `umpire` column is empty, keep the rows with
#'   `position == "HP"` and join them on `game_pk`.
#' * Each game has one crew. A postponed game lists the crew that worked it.
#' * Spring training, exhibition and All-Star games are not included.
#' * Before 2000, MLB often lists only part of a crew, and games it lists no
#'   umpires for have no rows.
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. The default is every season since 2008. (Min: 1988) From March 1
#'   until the first games are published, the new season has no file yet: the
#'   call warns about it and returns the other seasons.
#' @return Returns a `baseballr_data` tibble, newest game first:
#'
#'    |col_name  |types     |description                                          |
#'    |:---------|:---------|:----------------------------------------------------|
#'    |id        |integer   |MLBAM id of the umpire.                              |
#'    |position  |character |`HP`, `1B`, `2B`, `3B`, plus `LF` and `RF` in games with six umpires (most of the postseason, and tiebreakers). |
#'    |name      |character |Umpire name.                                         |
#'    |game_pk   |integer   |MLB game id.                                         |
#'    |game_date |IDate     |Official date of the game.                           |
#'    |season    |integer   |MLB season.                                          |
#'    |game_type |character |`R` regular season, `F` wild card, `D` division series, `L` league championship series, `W` World Series. |
#'
#' @export
#' @examples \donttest{
#'   try(load_umpire_ids(2024))
#' }
load_umpire_ids <- function(seasons = 2008:most_recent_mlb_season(), ...,
                            dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(
    seasons, "mlb_officials", "mlb_officials", 1988,
    "MLB umpires from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    transform = .umpire_ids_from_officials
  )
}

#' @rdname get_umpire_ids_petti
#' @title **(legacy) Load every MLB game's umpires and their MLBAM ids**
#' @description The old name of [load_umpire_ids()]; use that instead.
#' @inheritParams load_umpire_ids
#' @inherit load_umpire_ids return
#' @keywords legacy
#' @export
get_umpire_ids_petti <- load_umpire_ids
