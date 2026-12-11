# **Load the MLB leverage index table from the SportsDataverse data repo**

Leverage index by game state: one row per
[`load_mlb_we_table()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
state bucket (inning, half, base state, outs and score difference),
published per season from 2020 to the `mlb_game_state` release tag on
the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
Each plate appearance's swing is the win-expectancy change it causes,
with win expectancy read from one table pooled over every regular season
since 2015 and averaged over the season's own plate appearances; a
state's leverage index is its mean swing over the season's mean swing.
Extra half-innings open with the automatic runner on 2nd. Regular season
only.

## Usage

``` r
load_mlb_leverage_index(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.
  (Min: 2020)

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
| inning_capped | integer | Inning number with the ninth and every extra inning collapsed into 9, the same buckets as load_mlb_we_table. |
| half | character | Half-inning, top (away team batting) or bottom (home team batting). |
| base_state | character | Three-character pre-play base occupancy where each slot carries its base number when occupied and an underscore when empty, so \_\_\_ is bases empty and *2* is a runner on second only. |
| outs_start | integer | Outs already recorded when the plate appearance began (0-2). |
| score_diff_bucket | integer | Home score minus away score before the play, clipped to the range -6 through +6. |
| leverage_index | numeric | Expected absolute change in home win expectancy that a plate appearance starting in this state causes (WE read from one table pooled over the 2015-2026 regular seasons; the game's result after its last PA), divided by the season's plate-appearance-weighted average of that quantity, so 1.0 is an average situation and 2.0 twice as pivotal. |
| n | integer | Plate appearances in the season that started in this state bucket. |
| thin | logical | True when n is below 50, a small-sample flag; larger buckets also vary noticeably from one season to the next. |
| season | integer | MLB season (calendar year). |

## Examples

``` r
# \donttest{
  try(load_mlb_leverage_index(2024))
#> ── MLB leverage index table from the SportsDataverse data repo ─────────
#> ℹ Data updated: 2026-12-11 12:17:17 UTC
#> # A tibble: 4,945 × 9
#>    inning_capped half   base_state outs_start score_diff_bucket
#>            <int> <chr>  <chr>           <int>             <int>
#>  1             2 bottom ___                 1                -2
#>  2             5 bottom _23                 0                -4
#>  3             2 bottom ___                 1                -4
#>  4             4 bottom ___                 0                -3
#>  5             5 bottom 1_3                 0                -2
#>  6             1 top    _23                 2                -6
#>  7             8 top    1_3                 1                -2
#>  8             6 top    123                 2                -2
#>  9             2 top    1__                 0                 4
#> 10             2 top    12_                 0                 2
#> # ℹ 4,935 more rows
#> # ℹ 4 more variables: leverage_index <dbl>, n <int>, thin <lgl>,
#> #   season <int>
# }
```
