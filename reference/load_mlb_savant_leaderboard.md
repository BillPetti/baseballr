# **Load a Baseball Savant leaderboard, season by season**

Loads one of 36 Baseball Savant leaderboards for one or more seasons
from the SportsDataverse data repository. The files are updated during
the season. For a query of your own (another minimum, a date range), the
live functions such as
[`statcast_leaderboards()`](https://billpetti.github.io/baseballr/reference/statcast_leaderboards.md)
ask Baseball Savant directly.

## Usage

``` r
load_mlb_savant_leaderboard(
  board,
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- board:

  (character) The leaderboard to load. See *Boards* below.

- seasons:

  A vector of 4-digit years, `TRUE` for every season of the board, or
  (the default) the most recent season.

- ...:

  These dots are for future extensions and must be empty.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble (or, when `dbConnection` and `tablename` are
given, `NULL` after writing the table), with `season`, `variant` and
then Baseball Savant's own columns for that board in snake case.

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season (year). |
| variant | character | Which view of the board the row comes from, in Baseball Savant's own words (see *Details*). |

## Details

### Boards

|                            |              |
|----------------------------|--------------|
| `board`                    | first season |
| `active_spin`              | 2017         |
| `arm_angles`               | 2020         |
| `arm_strength`             | 2020         |
| `baserunning`              | 2016         |
| `baserunning_run_value`    | 2016         |
| `basestealing_run_value`   | 2016         |
| `bat_tracking`             | 2023         |
| `batted_ball`              | 2015         |
| `catch_probability`        | 2016         |
| `catcher_blocking`         | 2018         |
| `catcher_framing`          | 2018         |
| `catcher_stance`           | 2020         |
| `catcher_throwing`         | 2016         |
| `exit_velocity_barrels`    | 2015         |
| `expected_stats`           | 2015         |
| `fielding_run_value`       | 2016         |
| `home_runs`                | 2019         |
| `outfield_directional_oaa` | 2016         |
| `outfield_jump`            | 2016         |
| `outs_above_average`       | 2016         |
| `park_factors`             | 2015         |
| `percentile_rankings`      | 2015         |
| `pitch_arsenal_stats`      | 2019         |
| `pitch_arsenals`           | 2008         |
| `pitch_movement`           | 2017         |
| `pitch_tempo`              | 2010         |
| `pitcher_running_game`     | 2016         |
| `poptime`                  | 2015         |
| `running_splits`           | 2015         |
| `spin_direction`           | 2020         |
| `sprint_speed`             | 2015         |
| `swing_path`               | 2023         |
| `swing_take`               | 2008         |
| `swing_timing`             | 2023         |
| `timer_infractions`        | 2023         |
| `year_to_year`             | 2017         |

### Before counting rows

- Many boards hold more than one `variant` a season, so a player can
  have more than one row. Filter to one `variant` before counting
  players or adding up a column.

- `outs_above_average` has one variant per position beside `"all"`, and
  some players appear only under a position.

- `swing_take` holds only the 300 players with the most pitches in each
  variant and season.

- `home_runs` counts the postseason.

- `park_factors` covers the three years that end in `season`.

- The names in `variant` are Baseball Savant's own and differ by board:
  `"batter"`, `"Batter"` and `"Bat"` all occur.

- `year_to_year` repeats earlier seasons in every file, so load one
  season at a time. It has no file for the newest season until the next
  one starts.

## See also

[`statcast_spin_direction_comparison()`](https://billpetti.github.io/baseballr/reference/statcast_spin_direction_comparison.md),
which is built from the `spin_direction` board.

## Examples

``` r
# \donttest{
  try(load_mlb_savant_leaderboard("expected_stats", seasons = 2025))
#> ── MLB Baseball Savant expected_stats leaderboard from sportsdataverse d
#> ℹ Data updated: 2026-12-25 11:53:28 UTC
#> # A tibble: 600 × 19
#>    season variant `last_name, first_name` player_id  year    pa   bip
#>     <int> <chr>   <chr>                       <int> <int> <int> <int>
#>  1   2025 batter  Lindor, Francisco          596019  2025   732   520
#>  2   2025 batter  Devers, Rafael             646240  2025   729   419
#>  3   2025 batter  Ohtani, Shohei             660271  2025   727   426
#>  4   2025 batter  Schwarber, Kyle            656941  2025   724   408
#>  5   2025 batter  Olson, Matt                621566  2025   724   453
#>  6   2025 batter  Perdomo, Geraldo           672695  2025   720   533
#>  7   2025 batter  Soto, Juan                 665742  2025   715   447
#>  8   2025 batter  Rodríguez, Julio           677594  2025   710   502
#>  9   2025 batter  Arozarena, Randy           668227  2025   709   427
#> 10   2025 batter  Alonso, Pete               624413  2025   709   471
#> # ℹ 590 more rows
#> # ℹ 12 more variables: ba <dbl>, est_ba <dbl>,
#> #   est_ba_minus_ba_diff <dbl>, slg <dbl>, est_slg <dbl>,
#> #   est_slg_minus_slg_diff <dbl>, woba <dbl>, est_woba <dbl>,
#> #   est_woba_minus_woba_diff <dbl>, era <dbl>, xera <dbl>,
#> #   era_minus_xera_diff <dbl>
# }
```
