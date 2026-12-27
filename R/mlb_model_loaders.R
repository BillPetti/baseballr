# Loaders for the pre-computed MLB model datasets published on the
# sportsdataverse-data GitHub releases (tags mlb_hitting_models,
# mlb_pitching_models, mlb_fielding_models, mlb_game_state). One loader per
# dataset stem, mirroring sportsdataverse-py's load_mlb_* surface; all share
# .mlb_model_release_loader().

# Internal worker: validates seasons, builds release URLs for
# {stem}_{season}.rds under the given tag, downloads (optional progressr),
# applies `transform` (if any) to the combined frame, optionally writes into a
# DB, and tags the result baseballr_data. Also serves the per-season MLB
# play-by-play and NCAA release loaders (R/load_mlb_release.R,
# R/load_ncaa_baseball_release.R), which pass their own `max_season`.
#' @keywords internal
#' @noRd
.mlb_model_release_loader <- function(seasons, release_tag, file_prefix,
                                      min_season, description,
                                      dbConnection = NULL, tablename = NULL,
                                      max_season = most_recent_mlb_season(),
                                      transform = NULL) {
  old <- options(list(stringsAsFactors = FALSE, scipen = 999))
  on.exit(options(old), add = TRUE)

  in_db <- !is.null(dbConnection) && !is.null(tablename)

  if (isTRUE(seasons)) seasons <- min_season:max_season

  stopifnot(is.numeric(seasons),
            all(seasons >= min_season),
            all(seasons <= max_season))

  urls <- paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    release_tag, "/", file_prefix, "_", seasons, ".rds"
  )

  p <- NULL
  if (requireNamespace("progressr", quietly = TRUE)) {
    p <- progressr::progressor(along = seasons)
  }
  out <- lapply(urls, function(u) {
    res <- rds_from_url(u)
    if (!is.null(p)) p()
    res
  })
  out <- data.table::rbindlist(out, use.names = TRUE, fill = TRUE)
  if (!is.null(transform)) out <- transform(out)
  if (in_db) {
    # nothing published for the requested seasons: there is nothing to append
    if (nrow(out) > 0L) DBI::dbWriteTable(dbConnection, tablename, out, append = TRUE)
    return(invisible(NULL))
  }
  out |>
    make_baseballr_data(description, Sys.time())
}

# Season types the MLB model tables are published for (owner decision
# 2026-11-30): "regular" reads {stem}_{season}, "postseason" (wild card,
# division series, LCS, World Series) reads {stem}_postseason_{season} under
# the same release tag. Spring training, exhibitions and the All-Star Game are
# in neither. Mirrors sportsdataverse-py's `season_type=` loader keyword.
.mlb_model_season_types <- c("regular", "postseason")

#' @keywords internal
#' @noRd
.mlb_season_type_stem <- function(file_prefix, season_type) {
  if (!is.character(season_type) || length(season_type) != 1L || is.na(season_type) ||
      !season_type %in% .mlb_model_season_types) {
    cli::cli_abort(c(
      "{.arg season_type} must be {.val regular} or {.val postseason}.",
      "x" = "You supplied {.code {paste(deparse(season_type), collapse = \"\")}}."
    ))
  }
  if (identical(unname(season_type), "regular")) file_prefix else paste0(file_prefix, "_postseason")
}

#' @keywords internal
#' @noRd
.mlb_season_type_description <- function(description, season_type) {
  if (identical(unname(season_type), "postseason")) {
    sub("^MLB ", "MLB postseason ", description)
  } else {
    description
  }
}

#' @name mlb_model_loaders
#' @title
#' **Load pre-computed MLB model datasets from the SportsDataverse data repo**
#' @description Season-level loaders for the modeled MLB datasets published on
#'   the [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases),
#'   mirroring sportsdataverse-py's `load_mlb_*` loader surface:
#'
#' * `load_mlb_expected_stats()` / `load_mlb_expected_hr()` /
#'   `load_mlb_batter_projection()` -- hitting models (xBA/xwOBA-style
#'   expected stats, expected home runs, and blended batter projections).
#' * `load_mlb_stuff_plus()` / `load_mlb_command_plus()` / `load_mlb_xera()`
#'   -- pitching models (Stuff+, Command+, and expected ERA).
#' * `load_mlb_oaa()` / `load_mlb_catcher_framing()` -- fielding models
#'   (outs above average and catcher framing runs).
#' * `load_mlb_re24_matrix()` / `load_mlb_we_table()` / `load_mlb_wpa()` --
#'   game-state references (run-expectancy matrix, win-expectancy table, and
#'   per-play win probability added).
#'
#' [load_mlb_leverage_index()] and [load_mlb_oaa_direction()] load two more
#' tables from these tags and document their columns on their own pages.
#'
#' Coverage starts in 2015 (2016 for `load_mlb_batter_projection()`) and runs
#' through the most recent season.
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season.
#' @param ... Must be empty: a misspelled or positional argument is an error
#'   rather than silently ignored.
#' @param season_type `"regular"` (default) or `"postseason"`. Every table
#'   except `load_mlb_batter_projection()` and the game-state references is
#'   published per season type: `"regular"` reads `{stem}_{season}` (regular
#'   season games only) and `"postseason"` reads `{stem}_postseason_{season}`
#'   (wild card, division series, LCS and World Series), scored against the
#'   regular-season fit. Spring training, exhibitions and the All-Star Game are
#'   in neither. A season whose asset is not published yet is skipped with a
#'   warning; when no requested season is published the result is a tibble
#'   with no rows and no columns (sportsdataverse-py returns the documented
#'   columns with zero rows), so check `nrow()` before using its columns.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `baseballr_data` tibble. The row grain depends on the dataset:
#'
#' * `load_mlb_expected_stats()`, `load_mlb_expected_hr()`: one row per
#'   batter-season. `load_mlb_batter_projection()`: one row per batter per
#'   target season.
#' * `load_mlb_xera()`: one row per qualifying pitcher-season.
#'   `load_mlb_stuff_plus()`: one row per (pitcher, pitch type, season).
#'   `load_mlb_command_plus()`: one row per pitcher-season.
#' * `load_mlb_oaa()`: one row per (fielder, position, season).
#'   `load_mlb_catcher_framing()`: one row per catcher-season, with `abs_era`
#'   (logical) `TRUE` from 2026, when ball-strike challenges began.
#' * `load_mlb_re24_matrix()`: one row per base-out state.
#'   `load_mlb_we_table()`: one row per game-state bucket, keyed by
#'   `inning_capped`, `half`, `base_state`, `outs_start`, `score_diff_bucket`
#'   and `scheduled_innings`; `inning_capped` 10 is every inning past the
#'   scheduled ones, and `scheduled_innings` is 7 for most doubleheader games
#'   of 2020 and 2021 and 9 otherwise. Files downloaded before the December
#'   2026 rebuild mix extra innings with the 9th and have no
#'   `scheduled_innings`.
#'   `load_mlb_wpa()`: one row per plate appearance.
#' @examples
#' \donttest{
#'   try(load_mlb_expected_stats(2024))
#'   try(load_mlb_expected_stats(2024, season_type = "postseason"))
#' }
NULL

#' @rdname mlb_model_loaders
#' @export
load_mlb_expected_stats <- function(seasons = most_recent_mlb_season(), ...,
                                    season_type = "regular",
                                    dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_hitting_models",
    .mlb_season_type_stem("mlb_expected_stats", season_type), 2015,
    .mlb_season_type_description("MLB expected stats data from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_expected_hr <- function(seasons = most_recent_mlb_season(), ...,
                                 season_type = "regular",
                                 dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_hitting_models",
    .mlb_season_type_stem("mlb_expected_hr", season_type), 2015,
    .mlb_season_type_description("MLB expected home runs data from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_batter_projection <- function(seasons = most_recent_mlb_season(), ...,
                                       dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_hitting_models", "mlb_batter_projection", 2016,
    "MLB batter projection data from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_stuff_plus <- function(seasons = most_recent_mlb_season(), ...,
                                season_type = "regular",
                                dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_pitching_models",
    .mlb_season_type_stem("mlb_stuff_plus", season_type), 2015,
    .mlb_season_type_description("MLB Stuff+ data from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_command_plus <- function(seasons = most_recent_mlb_season(), ...,
                                  season_type = "regular",
                                  dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_pitching_models",
    .mlb_season_type_stem("mlb_command_plus", season_type), 2015,
    .mlb_season_type_description("MLB Command+ data from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_xera <- function(seasons = most_recent_mlb_season(), ...,
                          season_type = "regular",
                          dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_pitching_models",
    .mlb_season_type_stem("mlb_xera", season_type), 2015,
    .mlb_season_type_description("MLB expected ERA data from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_oaa <- function(seasons = most_recent_mlb_season(), ...,
                         season_type = "regular",
                         dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_fielding_models",
    .mlb_season_type_stem("mlb_oaa", season_type), 2015,
    .mlb_season_type_description("MLB outs above average data from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_catcher_framing <- function(seasons = most_recent_mlb_season(), ...,
                                     season_type = "regular",
                                     dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_fielding_models",
    .mlb_season_type_stem("mlb_catcher_framing", season_type), 2015,
    .mlb_season_type_description("MLB catcher framing data from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_re24_matrix <- function(seasons = most_recent_mlb_season(), ...,
                                 dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_game_state", "mlb_re24_matrix", 2015,
    "MLB run expectancy matrix from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_we_table <- function(seasons = most_recent_mlb_season(), ...,
                              dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_game_state", "mlb_we_table", 2015,
    "MLB win expectancy table from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @rdname mlb_model_loaders
#' @export
load_mlb_wpa <- function(seasons = most_recent_mlb_season(), ...,
                         dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_game_state", "mlb_wpa", 2015,
    "MLB win probability added data from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @title
#' **Load the MLB leverage index table from the SportsDataverse data repo**
#' @rdname load_mlb_leverage_index
#' @description Leverage index by game state: one row per
#'   [load_mlb_we_table()] state bucket (inning, half, base state, outs, score
#'   difference and scheduled innings), published per season from 2015 to the `mlb_game_state`
#'   release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   Each plate appearance's swing is the win-expectancy change it causes, with
#'   win expectancy read from one table pooled over every regular season since 2015
#'   (extra innings over the seasons with the same rule for them)
#'   and averaged over the season's own plate appearances; a state's leverage
#'   index is its mean swing over the season's mean swing. From 2020 on extra
#'   half-innings open with the automatic runner on 2nd. A seven-inning game is
#'   read as the nine-inning one with as many innings left. Regular season only.
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2015)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name          |types     |description |
#'    |:-----------------|:---------|:-----------|
#'    |inning_capped     |integer   |Inning number, with 10 for every inning past the scheduled ones, the same buckets as load_mlb_we_table. |
#'    |half              |character |Half-inning, top (away team batting) or bottom (home team batting). |
#'    |base_state        |character |Three-character pre-play base occupancy where each slot carries its base number when occupied and an underscore when empty, so ___ is bases empty and _2_ is a runner on second only. |
#'    |outs_start        |integer   |Outs already recorded when the plate appearance began (0-2). |
#'    |score_diff_bucket |integer   |Home score minus away score before the play, clipped to the range -6 through +6. |
#'    |scheduled_innings |integer   |Innings the game was scheduled for: 7 for most doubleheader games of 2020 and 2021, otherwise 9. |
#'    |leverage_index    |numeric   |Expected absolute change in home win expectancy that a plate appearance starting in this state causes (WE read from one table pooled over the 2015-2026 regular seasons; the game's result after its last PA), divided by the season's plate-appearance-weighted average of that quantity, so 1.0 is an average situation and 2.0 twice as pivotal. |
#'    |n                 |integer   |Plate appearances in the season that started in this state bucket. |
#'    |thin              |logical   |True when n is below 50, a small-sample flag; larger buckets also vary noticeably from one season to the next. |
#'    |season            |integer   |MLB season (calendar year). |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_leverage_index(2024))
#' }
load_mlb_leverage_index <- function(seasons = most_recent_mlb_season(), ...,
                                    dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_game_state", "mlb_leverage_index", 2015,
    "MLB leverage index table from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @title
#' **Load MLB outs above average by direction from the SportsDataverse data repo**
#' @rdname load_mlb_oaa_direction
#' @description [load_mlb_oaa()] split by the direction the fielder moved to
#'   the ball: one row per (fielder, position, direction, season), with
#'   direction `in`, `back` or `lateral`. The split re-groups the same scored
#'   balls in play (it is not a re-fit), so a fielder-position's rows (up to three) sum
#'   to its [load_mlb_oaa()] value and opportunities for the same
#'   `season_type`. Published to the
#'   `mlb_fielding_models` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   The producer builds it for every season from 2015, alongside
#'   [load_mlb_oaa()]; a season whose asset is not published yet comes back
#'   empty with a warning.
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2015)
#' @param season_type `"regular"` (default) reads `mlb_oaa_direction_{season}`;
#'   `"postseason"` reads `mlb_oaa_direction_postseason_{season}`, the
#'   postseason balls in play scored against the regular-season fit.
#' @return A `baseballr_data` tibble:
#'
#'    |col_name      |types     |description |
#'    |:-------------|:---------|:-----------|
#'    |fielder_id    |character |MLBAM player id of the fielder, as a string (as in [load_mlb_oaa()]). |
#'    |position      |integer   |Responsible fielding position (Savant `hit_location`, 2 = catcher ... 9 = right field); balls the pitcher fields are not scored. |
#'    |direction     |character |Direction the fielder moved to the ball: `in`, `back` or `lateral`. |
#'    |opportunities |integer   |Scored balls in play in that direction. |
#'    |oaa           |numeric   |Outs above average on those balls in play. |
#'    |season        |integer   |Season. |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_oaa_direction(2026))
#' }
load_mlb_oaa_direction <- function(seasons = most_recent_mlb_season(), ...,
                                   season_type = "regular",
                                   dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_fielding_models",
    .mlb_season_type_stem("mlb_oaa_direction", season_type), 2015,
    .mlb_season_type_description("MLB outs above average by direction from the SportsDataverse data repo", season_type),
    dbConnection = dbConnection, tablename = tablename)
}
