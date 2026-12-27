#' @rdname run_expectancy_code
#' @title **Generate run expectancy and related measures from Baseball Savant data**
#'
#' @description These functions allow a user to generate run expectancy and related measures and variables from Baseball Savant data. Measures and variables will be added to the data frame.
#' @param df A data frame generated from Baseball Savant.
#' @param level Whether you want run expectancy calculated at the plate appearance or pitch level. Defaults to plate appearance.
#' @return Returns the input Baseball Savant data frame (the same Statcast
#' pitch-level columns produced by [statcast_search()] -- see that function's
#' return value for the full column-by-column reference) with run-expectancy
#' columns appended. The appended columns are:
#'
#'  |col_name                        |types     |description |
#'  |:-------------------------------|:---------|:-----------|
#'  |final_pitch_game                |numeric   |1 if the row is the last pitch of the game, 0 otherwise. |
#'  |final_pitch_at_bat              |numeric   |1 if the row is the last pitch of the plate appearance, 0 otherwise. |
#'  |runs_scored_on_pitch            |numeric   |Runs that scored on the pitch (parsed from the play description, plus the batter on a home run). |
#'  |bat_score_after                 |numeric   |Batting team score after the pitch. |
#'  |final_pitch_inning              |numeric   |1 if the row is the last pitch of the half-inning, 0 otherwise. |
#'  |bat_score_start_inning          |numeric   |Batting team score at the start of the half-inning. |
#'  |bat_score_end_inning            |numeric   |Batting team score at the end of the half-inning. |
#'  |cum_runs_in_inning              |numeric   |Cumulative runs scored in the half-inning up to the pitch. |
#'  |runs_to_end_inning              |numeric   |Runs scored from the current state to the end of the half-inning. |
#'  |count_base_out_state            |character |Count, outs, and base-occupancy state string (pitch-level run expectancy). |
#'  |avg_re                          |numeric   |Average run expectancy for the current base-out (or count-base-out) state; `NA` for an unseen state. |
#'  |next_count_base_out_state       |character |Base-out (or count-base-out) state of the following event; `NA` when the input has no later event in that half-inning. |
#'  |next_avg_re                     |numeric   |Average run expectancy for the next state: 0 when there is no next state, `NA` for an unseen state. |
#'  |change_re                       |numeric   |Change in run expectancy between the current and next state; `NA` when either state is unseen. |
#'  |re24                            |numeric   |RE24: change in run expectancy plus runs scored on the pitch; `NA` when either state is unseen. |
#'
#'  At the plate-appearance level the analogous state columns are named
#'  `base_out_state` and `next_base_out_state`.
#'
#'  The run-expectancy table is built from the input itself, from the
#'  innings before the 9th. A state is **unseen** when the table has no row
#'  for it: a state that only occurs in the 9th inning or later, or (at the
#'  pitch level) a count-base-out state the sample never reaches. Its run
#'  expectancy is missing, not 0, so `change_re` and `re24` are `NA` for any
#'  event that starts or ends in one. sportsdataverse-py's `run_value()`
#'  follows the same convention (NaN for a state its matrix has no row for),
#'  though its matrix is built differently (from released play-by-play,
#'  leaving out only the bottom of the 9th and later), so the two can call
#'  different states unseen.
#'
#'  The next state is taken from the next row of the input in the same game,
#'  inning and half. When there is none, `next_avg_re` is 0: the end of the
#'  half-inning for a full game's pitches, but also a walk-off, or any event
#'  of a filtered input (one batter's pitches, say) that is the last one kept
#'  in its half-inning. Run it on every pitch of the games for RE24 values.
#'
#' @importFrom stringr str_count
#' @importFrom rlang .data
#' @export
#' @examples \donttest{
#'  try({
#'    df <- statcast_search(start_date = "2016-04-06", end_date = "2016-04-15",
#'                          playerid = 621043, player_type = 'batter')
#'    run_expectancy_code(df, level = "plate appearance")
#'  })
#' }

run_expectancy_code <- function(df, level = "plate appearance"){
  single_outs <- c("strikeout", "caught_stealing_2b", "pickoff_caught_stealing_2b",
                   "other_out", "caught_stealing_3b", "caught_stealing_home",
                   "field_out", "force_out", "pickoff_1b", "batter_interference",
                   "fielders_choice", "pickoff_2b", "pickoff_caught_stealing_3b",
                   "pickoff_caught_stealing_home")
  df <- df |>
    dplyr::arrange(.data$game_pk, .data$at_bat_number, .data$pitch_number) |>
    dplyr::group_by(.data$game_pk) |>
    dplyr::mutate(
      final_pitch_game = ifelse(dplyr::row_number() == dplyr::n(), 1, 0)) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data$game_pk, .data$at_bat_number, .data$inning_topbot) |>
    dplyr::mutate(
      final_pitch_at_bat = ifelse(.data$pitch_number == max(.data$pitch_number), 1, 0)) |>
    dplyr::ungroup()
  
  df <- df |>
    dplyr::arrange(.data$game_pk, .data$inning_topbot, .data$at_bat_number, .data$pitch_number) |>
    dplyr::mutate(
      runs_scored_on_pitch = stringr::str_count(.data$des, "scores"),
      runs_scored_on_pitch = ifelse(.data$events == "home_run", .data$runs_scored_on_pitch + 1, .data$runs_scored_on_pitch), 
      bat_score_after = .data$bat_score + .data$runs_scored_on_pitch) |>
    dplyr::arrange(.data$game_pk, .data$at_bat_number, .data$pitch_number) |>
    dplyr::group_by(.data$game_pk, .data$inning, .data$inning_topbot) |>
    dplyr::mutate(
      final_pitch_inning = ifelse(dplyr::row_number() == dplyr::n(), 1, 0)) |>
    dplyr::ungroup()

  # `bat_score` is the score before a pitch, so the runs of a half-inning's
  # last play are only in the score after it. Statcast gives that score; without
  # the column it is `bat_score_after`, which is NA for a pitch with no event.
  score_after <- if ("post_bat_score" %in% names(df)) "post_bat_score" else "bat_score_after"

  if (level == "plate appearance") {
    
    df <- df |>
      dplyr::group_by(.data$game_pk, .data$inning, .data$inning_topbot) |>
      dplyr::mutate(
        bat_score_start_inning = min(.data$bat_score),
        bat_score_end_inning = max(
          .data$bat_score, dplyr::coalesce(.data[[score_after]], .data$bat_score)),
        cum_runs_in_inning = cumsum(.data$runs_scored_on_pitch), 
        runs_to_end_inning = .data$bat_score_end_inning - .data$bat_score) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        base_out_state = paste(.data$outs_when_up, " outs, ", 
                               ifelse(!is.na(.data$on_1b), "1b", "_"), 
                               ifelse(!is.na(.data$on_2b),  "2b", "_"), 
                               ifelse(!is.na(.data$on_3b), "3b", "_")))
    
    re_table <- run_expectancy_table(df)
    
    df <- df |> 
      dplyr::left_join(re_table, by = "base_out_state")
    df <- df |> dplyr::filter(.data$final_pitch_at_bat == 1) |>
      dplyr::arrange(.data$game_pk, .data$inning, .data$inning_topbot) |>
      dplyr::group_by(.data$game_pk, .data$inning, .data$inning_topbot) |>
      dplyr::mutate(next_base_out_state = dplyr::lead(.data$base_out_state)) |>
      dplyr::ungroup() |> 
      dplyr::left_join(re_table, by = c("next_base_out_state" = "base_out_state")) |>
      dplyr::rename(
        "next_avg_re" = "avg_re.y", 
        "avg_re" = "avg_re.x") |>
      dplyr::mutate(
        # No next state (the half-inning is over): 0. A next state with no
        # row in the table is unseen: it stays NA, as in sportsdataverse-py.
        next_avg_re = ifelse(is.na(.data$next_base_out_state), 0, .data$next_avg_re),
        change_re = .data$next_avg_re - .data$avg_re,
        re24 = .data$change_re + .data$runs_scored_on_pitch) |>
      dplyr::arrange(.data$game_pk, .data$inning, .data$inning_topbot)
  }
  else {
    df <- df |>
      dplyr::group_by(.data$game_pk, .data$inning, .data$inning_topbot) |>
      dplyr::mutate(
        bat_score_start_inning = min(.data$bat_score),
        bat_score_end_inning = max(
          .data$bat_score, dplyr::coalesce(.data[[score_after]], .data$bat_score)),
        cum_runs_in_inning = cumsum(.data$runs_scored_on_pitch),
        runs_to_end_inning = .data$bat_score_end_inning - .data$bat_score) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        count_base_out_state = paste(.data$balls, "-", .data$strikes, ", ", .data$outs_when_up, " outs, ", 
                                     ifelse(!is.na(.data$on_1b), "1b", "_"), 
                                     ifelse(!is.na(.data$on_2b), "2b", "_"), 
                                     ifelse(!is.na(.data$on_3b), "3b", "_")))
    
    re_table <- run_expectancy_table(df, level = "pitch")
    
    df <- df |> 
      dplyr::left_join(re_table, by = "count_base_out_state")
    
    df <- df |> 
      dplyr::arrange(.data$game_pk, .data$inning, .data$inning_topbot) |>
      dplyr::group_by(.data$game_pk, .data$inning, .data$inning_topbot) |>
      dplyr::mutate(
        next_count_base_out_state = dplyr::lead(.data$count_base_out_state)) |>
      dplyr::ungroup() |>
      dplyr::left_join(re_table, by = c("next_count_base_out_state" = "count_base_out_state")) |>
      dplyr::rename(
        "next_avg_re" = "avg_re.y", 
        "avg_re" = "avg_re.x") |>
      dplyr::mutate(
        # No next state (the half-inning is over): 0. A next state with no
        # row in the table is unseen: it stays NA, as in sportsdataverse-py.
        next_avg_re = ifelse(is.na(.data$next_count_base_out_state),
                             0, .data$next_avg_re),
        change_re = .data$next_avg_re - .data$avg_re,
        runs_scored_on_pitch = ifelse(is.na(.data$runs_scored_on_pitch), 0, .data$runs_scored_on_pitch),
        re24 = .data$change_re + .data$runs_scored_on_pitch) |>
      dplyr::arrange(.data$game_pk, .data$inning, .data$inning_topbot)
  }
  
  return(df)
}

run_expectancy_table <- function(df, level = "plate appearance") {
  
  if (level == "plate appearance") {
    
    df <- df |>
      dplyr::filter(.data$final_pitch_at_bat == 1, .data$inning < 9) |>
      dplyr::group_by(.data$base_out_state) |>
      dplyr::summarise(avg_re = mean(.data$runs_to_end_inning, na.rm = TRUE)) |>
      dplyr::arrange(desc(.data$avg_re))
  } else {
    df <- df |>
      dplyr::filter(.data$inning < 9) |>
      dplyr::group_by(.data$count_base_out_state) |>
      dplyr::summarise(avg_re = mean(.data$runs_to_end_inning, na.rm = TRUE)) |>
      dplyr::arrange(desc(.data$avg_re))
  }
  return(df)
}
