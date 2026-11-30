# **Generate run expectancy and related measures from Baseball Savant data**

These functions allow a user to generate run expectancy and related
measures and variables from Baseball Savant data. Measures and variables
will be added to the data frame.

## Usage

``` r
run_expectancy_code(df, level = "plate appearance")
```

## Arguments

- df:

  A data frame generated from Baseball Savant.

- level:

  Whether you want run expectancy calculated at the plate appearance or
  pitch level. Defaults to plate appearance.

## Value

Returns the input Baseball Savant data frame (the same Statcast
pitch-level columns produced by
[`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
– see that function's return value for the full column-by-column
reference) with run-expectancy columns appended. The appended columns
are:

|  |  |  |
|----|----|----|
| col_name | types | description |
| final_pitch_game | numeric | 1 if the row is the last pitch of the game, 0 otherwise. |
| final_pitch_at_bat | numeric | 1 if the row is the last pitch of the plate appearance, 0 otherwise. |
| runs_scored_on_pitch | numeric | Runs that scored on the pitch (parsed from the play description, plus the batter on a home run). |
| bat_score_after | numeric | Batting team score after the pitch. |
| final_pitch_inning | numeric | 1 if the row is the last pitch of the half-inning, 0 otherwise. |
| bat_score_start_inning | numeric | Batting team score at the start of the half-inning. |
| bat_score_end_inning | numeric | Batting team score at the end of the half-inning. |
| cum_runs_in_inning | numeric | Cumulative runs scored in the half-inning up to the pitch. |
| runs_to_end_inning | numeric | Runs scored from the current state to the end of the half-inning. |
| count_base_out_state | character | Count, outs, and base-occupancy state string (pitch-level run expectancy). |
| avg_re | numeric | Average run expectancy for the current base-out (or count-base-out) state; `NA` for an unseen state. |
| next_count_base_out_state | character | Base-out (or count-base-out) state of the following event; `NA` when the input has no later event in that half-inning. |
| next_avg_re | numeric | Average run expectancy for the next state: 0 when there is no next state, `NA` for an unseen state. |
| change_re | numeric | Change in run expectancy between the current and next state; `NA` when either state is unseen. |
| re24 | numeric | RE24: change in run expectancy plus runs scored on the pitch; `NA` when either state is unseen. |

At the plate-appearance level the analogous state columns are named
`base_out_state` and `next_base_out_state`.

The run-expectancy table is built from the input itself, from the
innings before the 9th. A state is **unseen** when the table has no row
for it: a state that only occurs in the 9th inning or later, or (at the
pitch level) a count-base-out state the sample never reaches. Its run
expectancy is missing, not 0, so `change_re` and `re24` are `NA` for any
event that starts or ends in one. sportsdataverse-py's `run_value()`
follows the same convention (NaN for a state its matrix has no row for),
though its matrix is built differently (from released play-by-play,
leaving out only the bottom of the 9th and later), so the two can call
different states unseen.

The next state is taken from the next row of the input in the same game,
inning and half. When there is none, `next_avg_re` is 0: the end of the
half-inning for a full game's pitches, but also a walk-off, or any event
of a filtered input (one batter's pitches, say) that is the last one
kept in its half-inning. Run it on every pitch of the games for RE24
values.

## Examples

``` r
# \donttest{
 try({
   df <- statcast_search(start_date = "2016-04-06", end_date = "2016-04-15",
                         playerid = 621043, player_type = 'batter')
   run_expectancy_code(df, level = "plate appearance")
 })
#> # A tibble: 42 × 134
#>    pitch_type game_date  release_speed release_pos_x release_pos_z
#>    <chr>      <date>             <dbl>         <dbl>         <dbl>
#>  1 SL         2016-04-06          80.2         -2.46          6.94
#>  2 FF         2016-04-06          94           -1.98          6.77
#>  3 CH         2016-04-06          86.1         -2.07          6.93
#>  4 SI         2016-04-06          91.7         -1.74          6.74
#>  5 CU         2016-04-06          77.7         -1.81          6.88
#>  6 FC         2016-04-07          90.2         -2.98          6.43
#>  7 FF         2016-04-07          99.1         -3.06          6.17
#>  8 FF         2016-04-07          98.8         -3.14          6.1 
#>  9 KC         2016-04-07          84.2         -1.01          6.67
#> 10 CH         2016-04-08          83.9         -0.98          6.1 
#> # ℹ 32 more rows
#> # ℹ 129 more variables: player_name <chr>, batter <dbl>, pitcher <dbl>,
#> #   events <chr>, description <chr>, spin_dir <lgl>,
#> #   spin_rate_deprecated <lgl>, break_angle_deprecated <lgl>,
#> #   break_length_deprecated <lgl>, zone <dbl>, des <chr>,
#> #   game_type <chr>, stand <chr>, p_throws <chr>, home_team <chr>,
#> #   away_team <chr>, type <chr>, hit_location <int>, bb_type <chr>, …
# }
```
