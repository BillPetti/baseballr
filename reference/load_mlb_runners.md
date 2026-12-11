# **Load MLB runner movements from the SportsDataverse data repo**

One row per runner movement (including the batter's own) of every MLB
game in a season, from the MLB Stats API game feed, published per season
to the `mlb_runners` release tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
`game_pk` and `at_bat_index` join it to
[`load_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/load_mlb_pbp.md).

## Usage

``` r
load_mlb_runners(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.
  (Min: 1988)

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
| game_pk | integer | statsapi game identifier; the join key to every other MLB release. |
| at_bat_index | integer | Zero-based index of the plate appearance within the game; joins to mlb_pbp and mlb_pitches. |
| runner_id | integer | statsapi person id of the baserunner. |
| origin_base | character | Base the runner occupied when the plate appearance began; null for the batter. |
| start_base | character | Base the runner started this movement from; null when the movement begins at the plate. |
| end_base | character | Base the runner finished on; null when retired or when scoring is recorded by `is_scoring_event`. |
| out_base | character | Base at which the runner was retired; null when not retired. |
| is_out | logical | Whether the runner was retired on this movement. |
| out_number | integer | Which out of the half-inning this retirement was; null when not retired. |
| event | character | Human-readable event that caused the movement. |
| event_type | character | Machine-readable event that caused the movement. |
| movement_reason | character | statsapi reason code for a movement not caused by the plate appearance itself (e.g. `r_stolen_base_2b`). |
| is_scoring_event | logical | Whether this movement scored a run. |
| rbi | logical | Whether the run was credited as an RBI to the batter. |
| earned | logical | Whether the run was earned against the responsible pitcher. |
| responsible_pitcher_id | integer | statsapi person id of the pitcher charged with the runner. |

## Examples

``` r
# \donttest{
  try(load_mlb_runners(2020))
#> ── MLB runner movements from the SportsDataverse data repo ─────────────
#> ℹ Data updated: 2026-12-11 12:17:21 UTC
#> # A tibble: 95,346 × 16
#>    game_pk at_bat_index runner_id origin_base start_base end_base
#>      <int>        <int>     <int> <chr>       <chr>      <chr>   
#>  1  630099            0    641658 NA          NA         1B      
#>  2  630099            1    641658 1B          1B         2B      
#>  3  630099            1    596115 NA          NA         1B      
#>  4  630099            2    571448 NA          NA         2B      
#>  5  630099            2    596115 1B          1B         3B      
#>  6  630099            2    596115 1B          3B         score   
#>  7  630099            2    641658 2B          2B         score   
#>  8  630099            3    453568 NA          NA         NA      
#>  9  630099            4    658069 NA          NA         NA      
#> 10  630099            5    553869 NA          NA         NA      
#> # ℹ 95,336 more rows
#> # ℹ 10 more variables: out_base <chr>, is_out <lgl>, out_number <int>,
#> #   event <chr>, event_type <chr>, movement_reason <chr>,
#> #   is_scoring_event <lgl>, rbi <lgl>, earned <lgl>,
#> #   responsible_pitcher_id <int>
# }
```
