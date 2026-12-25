# **Compare the spin direction of two pitches a pitcher throws**

One row per pitcher who throws both pitches, with the direction each one
spins out of the hand (`measured`), the direction its movement implies
(`inferred`) and how far apart the two pitches are. Pitches that leave
the hand with the same or the opposite spin are hard for a hitter to
tell apart. The same comparison is a page on [Baseball
Savant](https://baseballsavant.mlb.com/leaderboard/spin-direction-comparison).

## Usage

``` r
statcast_spin_direction_comparison(
  season,
  pitch_a = "FF",
  pitch_b = "CH",
  ...,
  min_pitches = 100,
  pitcher_view = TRUE,
  board = NULL
)
```

## Arguments

- season:

  (integer) Season (year), 2020 or later.

- pitch_a, pitch_b:

  (character) The two pitches, as a code or a name in any case: `"FF"`
  (4-Seam Fastball), `"SI"` (Sinker), `"FC"` (Cutter), `"SL"` (Slider),
  `"ST"` (Sweeper), `"SV"` (Slurve), `"CU"` (Curveball), `"CH"`
  (Changeup) or `"FS"` (Split-Finger).

- ...:

  These dots are for future extensions and must be empty.

- min_pitches:

  (integer) Leave out a pitch thrown fewer times than this. Baseball
  Savant only lists a pitch thrown often enough (at least 324 times in
  2026), so a low number changes nothing.

- pitcher_view:

  (logical) `TRUE` (the default) gives the directions as the pitcher
  sees them, `FALSE` as the batter does.

- board:

  (data frame) The `spin_direction` board already loaded with
  [`load_mlb_savant_leaderboard()`](https://billpetti.github.io/baseballr/reference/load_mlb_savant_leaderboard.md),
  to compare several pairs without reading it again. Only the rows of
  `season` are used. `NULL` (the default) loads it.

## Value

A `baseballr_data` tibble, the closest pairs first:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season (year). |
| player_id | integer | Pitcher's MLBAM id. |
| player_name | character | Pitcher's name, last name first. |
| pitch_hand | character | Throwing hand, `"R"` or `"L"`. |
| pitch_a | character | Code of the first pitch. |
| pitch_b | character | Code of the second pitch. |
| n_pitches_a | integer | Times the first pitch was thrown. |
| n_pitches_b | integer | Times the second pitch was thrown. |
| release_speed_a | numeric | Average speed of the first pitch, in miles an hour. |
| release_speed_b | numeric | Average speed of the second pitch, in miles an hour. |
| spin_rate_a | integer | Average spin of the first pitch, in revolutions a minute. |
| spin_rate_b | integer | Average spin of the second pitch, in revolutions a minute. |
| movement_inches_a | numeric | Movement of the first pitch, in inches. |
| movement_inches_b | numeric | Movement of the second pitch, in inches. |
| active_spin_a | numeric | Share of the first pitch's spin that moves the ball, 0 to 1. |
| active_spin_b | numeric | Share of the second pitch's spin that moves the ball, 0 to 1. |
| measured_direction_a | numeric | Spin direction of the first pitch out of the hand, as tracked, in degrees. |
| measured_direction_b | numeric | Spin direction of the second pitch out of the hand, as tracked, in degrees. |
| inferred_direction_a | numeric | Spin direction the first pitch's movement implies, in degrees. |
| inferred_direction_b | numeric | Spin direction the second pitch's movement implies, in degrees. |
| measured_diff | numeric | Measured direction of the second pitch minus the first, the short way round, -180 to 180. |
| inferred_diff | numeric | Inferred direction of the second pitch minus the first, the short way round, -180 to 180. |

## Details

Directions are degrees clockwise from 12 o'clock on a clock face, so 30
is 1:00 and 270 is 9:00. A difference near 0 means the two pitches spin
the same way, and one near 180 (or -180) means they mirror each other.

## Examples

``` r
# \donttest{
  try(statcast_spin_direction_comparison(2025, "FF", "CU"))
#> ── MLB spin direction comparison from the Baseball Savant spin direction
#> ℹ Data updated: 2026-12-25 06:46:32 UTC
#> # A tibble: 41 × 22
#>    season player_id player_name   pitch_hand pitch_a pitch_b n_pitches_a
#>     <int>     <int> <chr>         <chr>      <chr>   <chr>         <int>
#>  1   2025    676962 Brown, Ben    R          FF      CU              948
#>  2   2025    622608 Senzatela, A… R          FF      CU             1298
#>  3   2025    642547 Peralta, Fre… R          FF      CU             1651
#>  4   2025    656427 Flaherty, Ja… R          FF      CU             1285
#>  5   2025    663623 Irvin, Jake   R          FF      CU              938
#>  6   2025    607625 Lugo, Seth    R          FF      CU              498
#>  7   2025    670280 Bednar, David R          FF      CU              450
#>  8   2025    686973 Varland, Lou… R          FF      CU              482
#>  9   2025    669467 Pallante, An… R          FF      CU             1198
#> 10   2025    434378 Verlander, J… R          FF      CU             1179
#> # ℹ 31 more rows
#> # ℹ 15 more variables: n_pitches_b <int>, release_speed_a <dbl>,
#> #   release_speed_b <dbl>, spin_rate_a <int>, spin_rate_b <int>,
#> #   movement_inches_a <dbl>, movement_inches_b <dbl>,
#> #   active_spin_a <dbl>, active_spin_b <dbl>,
#> #   measured_direction_a <dbl>, measured_direction_b <dbl>,
#> #   inferred_direction_a <dbl>, inferred_direction_b <dbl>, …
# }
```
