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
#> ── NCAA baseball team box scores from the SportsDataverse data repo ────
#> ℹ Data updated: 2026-12-11 12:17:48 UTC
#> # A tibble: 1,551,860 × 15
#>    contest_id category stat  period     away_team   away_value home_team
#>    <chr>      <chr>    <chr> <chr>      <chr>       <chr>      <chr>    
#>  1 1829869    NA       App   total      Hawaii Hilo 0          Hawaii   
#>  2 1829869    NA       App   1st Inning Hawaii Hilo 0          Hawaii   
#>  3 1829869    NA       App   2nd Inning Hawaii Hilo 0          Hawaii   
#>  4 1829869    NA       App   3rd Inning Hawaii Hilo 0          Hawaii   
#>  5 1829869    NA       App   4th Inning Hawaii Hilo 0          Hawaii   
#>  6 1829869    NA       App   5th Inning Hawaii Hilo 0          Hawaii   
#>  7 1829869    NA       App   6th Inning Hawaii Hilo 0          Hawaii   
#>  8 1829869    NA       App   7th Inning Hawaii Hilo 0          Hawaii   
#>  9 1829869    NA       App   8th Inning Hawaii Hilo 0          Hawaii   
#> 10 1829869    NA       App   9th Inning Hawaii Hilo 0          Hawaii   
#> # ℹ 1,551,850 more rows
#> # ℹ 8 more variables: home_value <chr>, source <chr>,
#> #   espn_game_id <chr>, game_key <chr>, game_date <chr>,
#> #   location <chr>, attendance <int>, season <int>
# }
```
