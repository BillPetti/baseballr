# **Load NCAA baseball team box scores from the SportsDataverse data repo**

The team box score of every NCAA baseball game in a season in long form:
one row per game, stat and period (the game total and each inning), with
the away and home values side by side, from the stats.ncaa.org box
scores, published per season to the `ncaa_baseball_team_stats` release
tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
A season is several million rows; filter on `period == "total"` for the
game totals.

## Usage

``` r
load_ncaa_baseball_team_stats(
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
| category | character | Box-score section; `NA` in the current release. |
| stat | character | Stat abbreviation as stats.ncaa.org shows it (e.g. `R`, `H`, `AB`, `IP`). |
| period | character | `total` for the game, or the inning (`1st Inning`, `2nd Inning`, ...). |
| away_team | character | Away team name as stats.ncaa.org shows it. |
| away_value | character | Away team's value for the stat named by the row, as a string (the table is long/tidy, one stat per row). |
| home_team | character | Home team name as stats.ncaa.org shows it. |
| home_value | character | Home team's value for the stat named by the row, as a string (the table is long/tidy, one stat per row). |
| source | character | How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
| espn_game_id | character | ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
| game_key | character | NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball\_\* tables. |
| game_date | character | Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
| location | character | Venue and city as stats.ncaa.org shows it. |
| attendance | integer | Reported attendance. |
| season | integer | Season (calendar year). |

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_team_stats(2020))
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
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: Column 1 ['contest_id'] of item 1 is length 0. This (and 12 others like it) has been filled with NA (NULL for list columns) to make each item uniform.
#> ── NCAA baseball team box scores from the SportsDataverse data repo ────
#> ℹ Data updated: 2026-11-30 23:16:07 UTC
#> # A tibble: 1,551,860 × 15
#>    contest_id category stat  period away_team away_value home_team
#>    <chr>      <chr>    <chr> <chr>  <chr>     <chr>      <chr>    
#>  1 NA         NA       NA    NA     NA        NA         NA       
#>  2 NA         NA       NA    NA     NA        NA         NA       
#>  3 NA         NA       NA    NA     NA        NA         NA       
#>  4 NA         NA       NA    NA     NA        NA         NA       
#>  5 NA         NA       NA    NA     NA        NA         NA       
#>  6 NA         NA       NA    NA     NA        NA         NA       
#>  7 NA         NA       NA    NA     NA        NA         NA       
#>  8 NA         NA       NA    NA     NA        NA         NA       
#>  9 NA         NA       NA    NA     NA        NA         NA       
#> 10 NA         NA       NA    NA     NA        NA         NA       
#> # ℹ 1,551,850 more rows
#> # ℹ 8 more variables: home_value <chr>, source <chr>,
#> #   espn_game_id <chr>, game_key <chr>, game_date <chr>,
#> #   location <chr>, attendance <int>, season <int>
# }
```
