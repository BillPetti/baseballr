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

  Additional arguments passed to the underlying database write.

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
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: Column 1 ['game_key'] of item 1 is length 0. This (and 5 others like it) has been filled with NA (NULL for list columns) to make each item uniform.
#> ── NCAA baseball games from the SportsDataverse data repo ──────────────
#> ℹ Data updated: 2026-11-30 23:08:17 UTC
#> # A tibble: 6,603 × 10
#>    game_key contest_id game_pbp_id season source espn_game_id away_team
#>    <chr>    <chr>            <int>  <int> <chr>  <chr>        <chr>    
#>  1 NA       NA                  NA   2020 NA     NA           NA       
#>  2 NA       NA                  NA   2020 NA     NA           NA       
#>  3 NA       NA                  NA   2020 NA     NA           NA       
#>  4 NA       NA                  NA   2020 NA     NA           NA       
#>  5 NA       NA                  NA   2020 NA     NA           NA       
#>  6 NA       NA                  NA   2020 NA     NA           NA       
#>  7 NA       NA                  NA   2020 NA     NA           NA       
#>  8 NA       NA                  NA   2020 NA     NA           NA       
#>  9 NA       NA                  NA   2020 NA     NA           NA       
#> 10 NA       NA                  NA   2020 NA     NA           NA       
#> # ℹ 6,593 more rows
#> # ℹ 3 more variables: away_final <int>, home_team <chr>,
#> #   home_final <int>
# }
```
