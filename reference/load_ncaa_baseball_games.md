# **Load NCAA baseball games (one row per game) from the SportsDataverse data repo**

One row per NCAA baseball game in a season with its final score, from
stats.ncaa.org box scores, published per season to the
`ncaa_baseball_games` release tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
`game_key` joins it to the other `load_ncaa_baseball_*()` box-score
tables and to
[`load_ncaa_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_pbp.md).

## Usage

``` r
load_ncaa_baseball_games(
  seasons = most_recent_ncaa_baseball_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.
  (Min: 2012)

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
| game_key | character | NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball\_\* tables. |
| contest_id | character | stats.ncaa.org contest id of the game (the same value as `game_key`). |
| game_pbp_id | integer | stats.ncaa.org play-by-play page id; `NA` when not captured. |
| season | integer | Season (calendar year). |
| source | character | How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
| espn_game_id | character | ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
| away_team | character | Away team name as stats.ncaa.org shows it. |
| away_final | integer | Final runs scored by the away team. |
| home_team | character | Home team name as stats.ncaa.org shows it. |
| home_final | integer | Final runs scored by the home team. |

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_games(2020))
#> ── NCAA baseball games from the SportsDataverse data repo ──────────────
#> ℹ Data updated: 2026-12-11 12:17:27 UTC
#> # A tibble: 6,603 × 10
#>    game_key contest_id game_pbp_id season source  espn_game_id away_team
#>    <chr>    <chr>            <int>  <int> <chr>   <chr>        <chr>    
#>  1 1829869  1829869             NA   2020 capture NA           Hawaii H…
#>  2 1829969  1829969             NA   2020 capture NA           Hawaii H…
#>  3 1830135  1830135             NA   2020 capture 401200839    UIC      
#>  4 1830137  1830137             NA   2020 capture NA           Bowling …
#>  5 1830138  1830138             NA   2020 capture NA           Toledo   
#>  6 1830139  1830139             NA   2020 capture 401205273    Notre Da…
#>  7 1830140  1830140             NA   2020 capture NA           Washingt…
#>  8 1830141  1830141             NA   2020 capture NA           Missouri…
#>  9 1830142  1830142             NA   2020 capture NA           Southern…
#> 10 1830145  1830145             NA   2020 capture NA           Southern…
#> # ℹ 6,593 more rows
#> # ℹ 3 more variables: away_final <int>, home_team <chr>,
#> #   home_final <int>
# }
```
