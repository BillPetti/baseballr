# **Load NCAA baseball line scores (runs by inning) from the SportsDataverse data repo**

One row per team per inning of every NCAA baseball game in a season,
from stats.ncaa.org box scores, published per season to the
`ncaa_baseball_linescore` release tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).

## Usage

``` r
load_ncaa_baseball_linescore(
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
| contest_id | character | stats.ncaa.org contest id of the game (the same value as `game_key`). |
| team | character | Team name as stats.ncaa.org shows it. |
| home_away | character | `home` or `away`. |
| inning | character | Inning number (1-based; extra innings continue the sequence). |
| runs | integer | Runs the team scored in the inning; `NA` for an inning not batted (e.g. the home half of the 9th when ahead). |
| runs_total | integer | Total runs scored by the team across the whole game. |
| hits | integer | Team hits for the game (repeated on every inning row). |
| errors | integer | Team errors for the game (repeated on every inning row). |
| game_date | character | Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
| venue | character | Venue and city as stats.ncaa.org shows it (the same text as `location`). |
| attendance | integer | Reported attendance. |
| source | character | How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
| espn_game_id | character | ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
| game_key | character | NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball\_\* tables. |
| location | character | Venue and city as stats.ncaa.org shows it. |
| season | integer | Season (calendar year). |

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_linescore(2020))
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: Column 1 ['contest_id'] of item 1 is length 0. This (and 9 others like it) has been filled with NA (NULL for list columns) to make each item uniform.
#> ── NCAA baseball line scores from the SportsDataverse data repo ────────
#> ℹ Data updated: 2026-11-30 23:08:18 UTC
#> # A tibble: 42,372 × 16
#>    contest_id team  home_away inning  runs runs_total  hits errors
#>    <chr>      <chr> <chr>     <chr>  <int>      <int> <int>  <int>
#>  1 NA         NA    NA        NA         2          4     8      3
#>  2 NA         NA    NA        NA         0          4     8      3
#>  3 NA         NA    NA        NA         1          4     8      3
#>  4 NA         NA    NA        NA         0          4     8      3
#>  5 NA         NA    NA        NA         0          4     8      3
#>  6 NA         NA    NA        NA         0          4     8      3
#>  7 NA         NA    NA        NA         1          4     8      3
#>  8 NA         NA    NA        NA         0          4     8      3
#>  9 NA         NA    NA        NA         0          4     8      3
#> 10 NA         NA    NA        NA         1          5     5      0
#> # ℹ 42,362 more rows
#> # ℹ 8 more variables: game_date <chr>, venue <chr>, attendance <int>,
#> #   source <chr>, espn_game_id <chr>, game_key <chr>, location <chr>,
#> #   season <int>
# }
```
