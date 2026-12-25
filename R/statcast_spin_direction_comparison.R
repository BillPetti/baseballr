# Pitch codes on Baseball Savant's spin direction board.
.spin_pitches <- c(
  FF = "4-Seam Fastball", SI = "Sinker", FC = "Cutter", SL = "Slider",
  ST = "Sweeper", SV = "Slurve", CU = "Curveball", CH = "Changeup",
  FS = "Split-Finger"
)

#' @title
#' **Compare the spin direction of two pitches a pitcher throws**
#' @rdname statcast_spin_direction_comparison
#' @description One row per pitcher who throws both pitches, with the direction
#' each one spins out of the hand (`measured`), the direction its movement
#' implies (`inferred`) and how far apart the two pitches are. Pitches that
#' leave the hand with the same or the opposite spin are hard for a hitter to
#' tell apart. The same comparison is a page on
#' [Baseball Savant](https://baseballsavant.mlb.com/leaderboard/spin-direction-comparison).
#' @param season (integer) Season (year), 2020 or later.
#' @param pitch_a,pitch_b (character) The two pitches, as a code or a name in
#'   any case: `"FF"` (4-Seam Fastball), `"SI"` (Sinker), `"FC"` (Cutter),
#'   `"SL"` (Slider), `"ST"` (Sweeper), `"SV"` (Slurve), `"CU"` (Curveball),
#'   `"CH"` (Changeup) or `"FS"` (Split-Finger).
#' @param ... These dots are for future extensions and must be empty.
#' @param min_pitches (integer) Leave out a pitch thrown fewer times than this.
#'   Baseball Savant only lists a pitch thrown often enough (at least 324 times
#'   in 2026), so a low number changes nothing.
#' @param pitcher_view (logical) `TRUE` (the default) gives the directions as
#'   the pitcher sees them, `FALSE` as the batter does.
#' @param board (data frame) The `spin_direction` board already loaded with
#'   [load_mlb_savant_leaderboard()], to compare several pairs without reading
#'   it again. Only the rows of `season` are used. `NULL` (the default) loads it.
#' @return A `baseballr_data` tibble, the closest pairs first:
#'
#'    |col_name             |types     |description                                                                                  |
#'    |:--------------------|:---------|:--------------------------------------------------------------------------------------------|
#'    |season               |integer   |Season (year).                                                                               |
#'    |player_id            |integer   |Pitcher's MLBAM id.                                                                          |
#'    |player_name          |character |Pitcher's name, last name first.                                                             |
#'    |pitch_hand           |character |Throwing hand, `"R"` or `"L"`.                                                               |
#'    |pitch_a              |character |Code of the first pitch.                                                                     |
#'    |pitch_b              |character |Code of the second pitch.                                                                    |
#'    |n_pitches_a          |integer   |Times the first pitch was thrown.                                                            |
#'    |n_pitches_b          |integer   |Times the second pitch was thrown.                                                           |
#'    |release_speed_a      |numeric   |Average speed of the first pitch, in miles an hour.                                          |
#'    |release_speed_b      |numeric   |Average speed of the second pitch, in miles an hour.                                         |
#'    |spin_rate_a          |integer   |Average spin of the first pitch, in revolutions a minute.                                    |
#'    |spin_rate_b          |integer   |Average spin of the second pitch, in revolutions a minute.                                   |
#'    |movement_inches_a    |numeric   |Movement of the first pitch, in inches.                                                      |
#'    |movement_inches_b    |numeric   |Movement of the second pitch, in inches.                                                     |
#'    |active_spin_a        |numeric   |Share of the first pitch's spin that moves the ball, 0 to 1.                                 |
#'    |active_spin_b        |numeric   |Share of the second pitch's spin that moves the ball, 0 to 1.                                |
#'    |measured_direction_a |numeric   |Spin direction of the first pitch out of the hand, as tracked, in degrees.                   |
#'    |measured_direction_b |numeric   |Spin direction of the second pitch out of the hand, as tracked, in degrees.                  |
#'    |inferred_direction_a |numeric   |Spin direction the first pitch's movement implies, in degrees.                               |
#'    |inferred_direction_b |numeric   |Spin direction the second pitch's movement implies, in degrees.                              |
#'    |measured_diff        |numeric   |Measured direction of the second pitch minus the first, the short way round, -180 to 180.    |
#'    |inferred_diff        |numeric   |Inferred direction of the second pitch minus the first, the short way round, -180 to 180.    |
#'
#' @details
#' Directions are degrees clockwise from 12 o'clock on a clock face, so 30 is
#' 1:00 and 270 is 9:00. A difference near 0 means the two pitches spin the same
#' way, and one near 180 (or -180) means they mirror each other.
#'
#' @export
#' @examples \donttest{
#'   try(statcast_spin_direction_comparison(2025, "FF", "CU"))
#' }
statcast_spin_direction_comparison <- function(season, pitch_a = "FF",
                                               pitch_b = "CH", ...,
                                               min_pitches = 100,
                                               pitcher_view = TRUE,
                                               board = NULL) {
  rlang::check_required(season)
  rlang::check_dots_empty()
  first <- .mlb_savant_boards[["spin_direction"]]
  if (!is.numeric(season) || length(season) != 1L || is.na(season) ||
      season < first) {
    cli::cli_abort("{.arg season} must be one year, {first} or later.")
  }
  pitch_a <- .spin_pitch(pitch_a, "pitch_a")
  pitch_b <- .spin_pitch(pitch_b, "pitch_b")
  if (pitch_a == pitch_b) {
    cli::cli_abort(
      "{.arg pitch_a} and {.arg pitch_b} are both {.val {pitch_a}}. Name two different pitches."
    )
  }
  if (is.null(board)) {
    board <- load_mlb_savant_leaderboard("spin_direction", seasons = season)
  }
  make_baseballr_data(
    .spin_pairs(board, season, pitch_a, pitch_b, min_pitches, pitcher_view),
    "MLB spin direction comparison from the Baseball Savant spin direction leaderboard",
    Sys.time()
  )
}

# A pitch code from a code or a name, in any case.
#' @keywords internal
#' @noRd
.spin_pitch <- function(pitch, arg) {
  if (is.character(pitch) && length(pitch) == 1L && !is.na(pitch)) {
    key <- toupper(trimws(pitch))
    hit <- names(.spin_pitches) == key | toupper(.spin_pitches) == key
    if (any(hit)) return(names(.spin_pitches)[hit])
  }
  known <- paste0(names(.spin_pitches), " (", .spin_pitches, ")")
  cli::cli_abort(
    "{.arg {arg}} must be one of these pitches: {known}.",
    call = rlang::caller_env()
  )
}

# One row per pitcher who throws both pitches.
#' @keywords internal
#' @noRd
.spin_pairs <- function(board, season, pitch_a, pitch_b, min_pitches,
                        pitcher_view) {
  if (nrow(board) == 0L) {
    # A failed read has no columns.
    board <- data.frame(
      season = integer(), player_id = integer(),
      `last_name, first_name` = character(), pitch_hand = character(),
      api_pitch_type = character(), n_pitches = integer(),
      release_speed = numeric(), spin_rate = integer(),
      movement_inches = numeric(), active_spin = numeric(),
      hawkeye_measured = numeric(), movement_inferred = numeric(),
      check.names = FALSE
    )
  }
  board <- as.data.frame(board)
  # The board on the website has a year column where the release has season.
  board_season <- board[["season"]] %||% board[["year"]] %||%
    rep(season, nrow(board))
  sign <- if (isTRUE(pitcher_view)) 1 else -1
  one_pitch <- function(code) {
    keep <- board_season == season & board$api_pitch_type == code &
      board$n_pitches >= min_pitches
    board[which(keep), , drop = FALSE]
  }
  a <- one_pitch(pitch_a)
  b <- one_pitch(pitch_b)
  both <- intersect(a$player_id, b$player_id)
  a <- a[match(both, a$player_id), , drop = FALSE]
  b <- b[match(both, b$player_id), , drop = FALSE]

  direction <- function(x) ((180 - x) * sign) %% 360
  apart <- function(from, to) ((to - from + 180) %% 360) - 180
  measured_a <- direction(a$hawkeye_measured)
  measured_b <- direction(b$hawkeye_measured)
  inferred_a <- direction(a$movement_inferred)
  inferred_b <- direction(b$movement_inferred)
  n <- length(both)

  out <- data.frame(
    season = rep(as.integer(season), n),
    player_id = as.integer(both),
    player_name = as.character(a[["last_name, first_name"]]),
    pitch_hand = as.character(a$pitch_hand),
    pitch_a = rep(pitch_a, n),
    pitch_b = rep(pitch_b, n),
    n_pitches_a = as.integer(a$n_pitches),
    n_pitches_b = as.integer(b$n_pitches),
    release_speed_a = as.numeric(a$release_speed),
    release_speed_b = as.numeric(b$release_speed),
    spin_rate_a = as.integer(a$spin_rate),
    spin_rate_b = as.integer(b$spin_rate),
    movement_inches_a = as.numeric(a$movement_inches),
    movement_inches_b = as.numeric(b$movement_inches),
    active_spin_a = as.numeric(a$active_spin),
    active_spin_b = as.numeric(b$active_spin),
    measured_direction_a = measured_a,
    measured_direction_b = measured_b,
    inferred_direction_a = inferred_a,
    inferred_direction_b = inferred_b,
    measured_diff = apart(measured_a, measured_b),
    inferred_diff = apart(inferred_a, inferred_b)
  )
  out[order(abs(out$measured_diff), out$player_id), , drop = FALSE]
}
