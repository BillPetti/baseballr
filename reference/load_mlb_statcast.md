# **Load a season of Statcast pitches from the SportsDataverse data repo**

Every Statcast pitch of a season, as Baseball Savant's search CSV
returns it (the
[`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
columns), published per season to the `mlb_statcast` release tag on the
[sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
One download replaces a season of week-by-week
[`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
calls. The runner ids `on_1b`, `on_2b` and `on_3b` are returned as
integers (the release stores them as doubles), as sportsdataverse-py
does.

## Usage

``` r
load_mlb_statcast(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.
  (Min: 2015)

- ...:

  Must be empty: a misspelled or positional argument is an error rather
  than silently ignored.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble:

|  |  |  |
|----|----|----|
| col_name | types | description |
| pitch_type | character | Abbreviation of the pitch type thrown (e.g. FF, SL, CH). |
| game_date | character | Date the game was played. |
| release_speed | numeric | Pitch velocity out of the hand (mph). |
| release_pos_x | numeric | Horizontal release position of the ball, catcher's perspective (feet). |
| release_pos_z | numeric | Vertical release position of the ball, catcher's perspective (feet). |
| player_name | character | Batter name, `Last, First` (Baseball Savant's batter-side `player_name`). |
| batter | integer | MLBAM ID for the batter. |
| pitcher | integer | MLBAM player id of the pitcher. |
| events | character | Plate-appearance result on the pitch that ended it (e.g. `single`, `strikeout`, `walk`); null on every other pitch. |
| description | character | Pitch outcome (e.g. `ball`, `called_strike`, `swinging_strike`, `foul`, `hit_into_play`). |
| spin_dir | numeric | Deprecated spin direction field, no longer populated. |
| spin_rate_deprecated | numeric | Deprecated legacy spin-rate field, no longer populated. |
| break_angle_deprecated | numeric | Deprecated legacy break-angle field, no longer populated. |
| break_length_deprecated | numeric | Deprecated legacy break-length field, no longer populated. |
| zone | numeric | Strike-zone region the pitch crossed (1-14 Gameday zone). |
| des | character | Full text description of the play. |
| game_type | character | Game-type code; spring training (`S`) and exhibition (`E`) games are included alongside `R` and the postseason. |
| stand | character | Side of the plate the batter is standing (L or R). |
| p_throws | character | Hand the pitcher throws with (L or R). |
| home_team | character | Home team abbreviation (e.g. `SF`). |
| away_team | character | Away team abbreviation (e.g. `LAD`). |
| type | character | Pitch result class – `B` ball, `S` strike (including fouls), `X` ball in play. |
| hit_location | numeric | Fielder position number that fielded the ball. |
| bb_type | character | Batted-ball type (ground_ball, line_drive, fly_ball, popup). |
| balls | integer | Ball count before the pitch. |
| strikes | integer | Strike count before the pitch. |
| game_year | integer | Season year of the game. |
| pfx_x | numeric | Horizontal pitch movement from the catcher's perspective (feet). |
| pfx_z | numeric | Vertical pitch movement from the catcher's perspective (feet). |
| plate_x | numeric | Horizontal position of the pitch crossing the plate (feet from center). |
| plate_z | numeric | Vertical position of the pitch crossing the plate (feet above ground). |
| on_3b | integer | MLBAM ID of the runner on third base, if any; published as a float and cast to Int64 by the loader. |
| on_2b | integer | MLBAM ID of the runner on second base, if any; published as a float and cast to Int64 by the loader. |
| on_1b | integer | MLBAM ID of the runner on first base, if any; published as a float and cast to Int64 by the loader. |
| outs_when_up | integer | Number of outs when the batter came to the plate. |
| inning | integer | Inning number. |
| inning_topbot | character | Half of the inning (Top or Bot). |
| hc_x | numeric | Hit coordinate X on the field diagram. |
| hc_y | numeric | Hit coordinate Y on the field diagram. |
| tfs_deprecated | numeric | Deprecated time-from-start field, no longer populated. |
| tfs_zulu_deprecated | numeric | Deprecated Zulu time-from-start field, no longer populated. |
| umpire | numeric | Deprecated umpire field; always null. |
| sv_id | character | Deprecated Sportvision/Statcast pitch identifier, no longer populated. |
| vx0 | numeric | Velocity of the pitch in the x-direction at y=50 ft (ft/s). |
| vy0 | numeric | Velocity of the pitch in the y-direction at y=50 ft (ft/s). |
| vz0 | numeric | Velocity of the pitch in the z-direction at y=50 ft (ft/s). |
| ax | numeric | Acceleration of the pitch in the x-direction at y=50 ft (ft/s^2). |
| ay | numeric | Acceleration of the pitch in the y-direction at y=50 ft (ft/s^2). |
| az | numeric | Acceleration of the pitch in the z-direction at y=50 ft (ft/s^2). |
| sz_top | numeric | Top of the batter's strike zone for the pitch (feet). |
| sz_bot | numeric | Bottom of the batter's strike zone for the pitch (feet). |
| hit_distance_sc | numeric | Statcast-measured projected distance of the batted ball (feet). |
| launch_speed | numeric | Exit velocity of the batted ball (mph). |
| launch_angle | numeric | Vertical launch angle of the batted ball (degrees). |
| effective_speed | numeric | Perceived velocity adjusted for release extension (mph). |
| release_spin_rate | numeric | Spin rate of the pitch at release (rpm). |
| release_extension | numeric | Distance toward the plate at release (feet). |
| game_pk | integer | Unique MLB game identifier. |
| fielder_2 | integer | MLBAM ID of the catcher. |
| fielder_3 | integer | MLBAM ID of the first baseman. |
| fielder_4 | integer | MLBAM ID of the second baseman. |
| fielder_5 | integer | MLBAM ID of the third baseman. |
| fielder_6 | integer | MLBAM ID of the shortstop. |
| fielder_7 | integer | MLBAM ID of the left fielder. |
| fielder_8 | integer | MLBAM ID of the center fielder. |
| fielder_9 | integer | MLBAM ID of the right fielder. |
| release_pos_y | numeric | Release position of the ball toward the plate (feet). |
| estimated_ba_using_speedangle | numeric | Expected batting average based on exit velocity and launch angle. |
| estimated_woba_using_speedangle | numeric | Expected wOBA based on exit velocity and launch angle. |
| woba_value | numeric | wOBA value assigned to the event. |
| woba_denom | numeric | wOBA denominator (plate-appearance weight) for the event. |
| babip_value | numeric | BABIP value assigned to the event (0 or 1). |
| iso_value | numeric | Isolated power value assigned to the event. |
| launch_speed_angle | numeric | Batted-ball classification code (1-6) from exit velocity and angle. |
| at_bat_number | integer | Sequential plate-appearance number within the game. |
| pitch_number | integer | Pitch number within the plate appearance. |
| pitch_name | character | Full name of the pitch type (e.g. 4-Seam Fastball, Slider). |
| home_score | integer | Home team score before the pitch (see post_home_score). |
| away_score | integer | Away team score before the pitch (see post_away_score). |
| bat_score | integer | Batting team score before the pitch. |
| fld_score | integer | Fielding team score before the pitch. |
| post_away_score | integer | Away team score after the pitch. |
| post_home_score | integer | Home team score after the pitch. |
| post_bat_score | integer | Batting team score after the pitch. |
| post_fld_score | integer | Fielding team score after the pitch. |
| if_fielding_alignment | character | Infield defensive alignment (Standard, Strategic, Infield shift). |
| of_fielding_alignment | character | Outfield defensive alignment (Standard, Strategic, 4th outfielder). |
| spin_axis | numeric | Spin axis of the pitch as a clock-face angle (degrees). |
| delta_home_win_exp | numeric | Change in home team win expectancy on the play. |
| delta_run_exp | numeric | Change in run expectancy on the play. |
| bat_speed | numeric | Bat speed at the point of contact (mph). |
| swing_length | numeric | Length of the swing path to contact (feet). |
| miss_distance | numeric | How far the bat missed the ball on a swing and miss (Savant bat tracking); null on every other pitch and before bat tracking. |
| estimated_slg_using_speedangle | numeric | Expected slugging based on exit velocity and launch angle. |
| delta_pitcher_run_exp | numeric | Change in run expectancy credited to the pitcher. |
| hyper_speed | numeric | Adjusted (90th-percentile) exit velocity (mph). |
| home_score_diff | integer | Home team score minus away team score before the pitch. |
| bat_score_diff | integer | Batting team score minus fielding team score before the pitch. |
| home_win_exp | numeric | Home team win expectancy before the play. |
| bat_win_exp | numeric | Batting team win expectancy before the play. |
| age_pit_legacy | integer | Pitcher age using the legacy calculation. |
| age_bat_legacy | integer | Batter age using the legacy calculation. |
| age_pit | integer | Pitcher age for the season. |
| age_bat | integer | Batter age for the season. |
| n_thruorder_pitcher | integer | Times through the order the pitcher is facing the lineup. |
| n_priorpa_thisgame_player_at_bat | integer | Number of prior plate appearances by the batter in the game. |
| pitcher_days_since_prev_game | numeric | Days since the pitcher's previous game appearance. |
| batter_days_since_prev_game | numeric | Days since the batter's previous game appearance. |
| pitcher_days_until_next_game | numeric | Days until the pitcher's next game appearance. |
| batter_days_until_next_game | numeric | Days until the batter's next game appearance. |
| api_break_z_with_gravity | numeric | Vertical pitch break including gravity (inches). |
| api_break_x_arm | numeric | Horizontal pitch break to the pitcher's arm side (inches). |
| api_break_x_batter_in | numeric | Horizontal pitch break toward/away from the batter (inches). |
| arm_angle | numeric | Pitcher's arm angle at release (degrees). |
| attack_angle | numeric | Angle of the bat's path at contact (degrees). |
| attack_direction | numeric | Horizontal direction of the swing at contact (degrees). |
| swing_path_tilt | numeric | Vertical tilt of the swing path (degrees). |
| intercept_ball_minus_batter_pos_x_inches | numeric | Horizontal offset of ball-bat intercept from batter position (inches). |
| intercept_ball_minus_batter_pos_y_inches | numeric | Depth offset of ball-bat intercept from batter position (inches). |
| season | integer | Season (calendar year). |

## Examples

``` r
# \donttest{
  try(load_mlb_statcast(2020))
#> ── MLB Statcast pitches from the SportsDataverse data repo ─────────────
#> ℹ Data updated: 2026-12-11 12:17:26 UTC
#> # A tibble: 316,350 × 120
#>    pitch_type game_date  release_speed release_pos_x release_pos_z
#>    <chr>      <chr>              <dbl>         <dbl>         <dbl>
#>  1 NA         2020-03-01            NA            NA            NA
#>  2 NA         2020-03-01            NA            NA            NA
#>  3 NA         2020-03-01            NA            NA            NA
#>  4 NA         2020-03-01            NA            NA            NA
#>  5 NA         2020-03-01            NA            NA            NA
#>  6 NA         2020-03-01            NA            NA            NA
#>  7 NA         2020-03-01            NA            NA            NA
#>  8 NA         2020-03-01            NA            NA            NA
#>  9 NA         2020-03-01            NA            NA            NA
#> 10 NA         2020-03-01            NA            NA            NA
#> # ℹ 316,340 more rows
#> # ℹ 115 more variables: player_name <chr>, batter <int>, pitcher <int>,
#> #   events <chr>, description <chr>, spin_dir <dbl>,
#> #   spin_rate_deprecated <dbl>, break_angle_deprecated <dbl>,
#> #   break_length_deprecated <dbl>, zone <dbl>, des <chr>,
#> #   game_type <chr>, stand <chr>, p_throws <chr>, home_team <chr>,
#> #   away_team <chr>, type <chr>, hit_location <dbl>, bb_type <chr>, …
# }
```
