# **Load NCAA baseball player box scores from the SportsDataverse data repo**

One row per player per box-score section (`batting`, `pitching`,
`fielding`) of every NCAA baseball game in a season, from stats.ncaa.org
box scores, published per season to the `ncaa_baseball_player_stats`
release tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
A stat that does not apply to the row's section is `NA`.

## Usage

``` r
load_ncaa_baseball_player_stats(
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
| team_id | character | stats.ncaa.org team id for this game's box score (per contest, not the season team id). |
| number | character | Jersey number. |
| name | character | Player name as the box score shows it. |
| position | character | Position the NCAA baseball feed reports for the player. |
| r | character | Runs scored. |
| ab | character | At bats. |
| h | character | Hits (batting) or hits allowed (pitching). |
| 2b | character | Doubles hit by the batter. |
| 3b | character | Triples hit by the batter. |
| tb | character | Total bases accumulated by the batter. |
| hr | character | Home runs. |
| rbi | character | Runs batted in. |
| bb | character | Walks (batting) or walks allowed (pitching). |
| hbp | character | Times the batter was hit by a pitch. |
| sf | character | Sacrifice flies hit by the batter. |
| sh | character | Sacrifice hits (bunts) laid down by the batter. |
| k | character | Strikeouts (batting). |
| opp_dp | character | Double plays turned by the opposing defense against this side. |
| cs | character | Times the baserunner was caught stealing. |
| picked | character | Times the baserunner was picked off. |
| sb | character | Stolen bases by the baserunner. |
| ibb | character | Intentional bases on balls drawn by the batter. |
| kl | character | Strikeouts looking – called third strikes, as opposed to swinging strikeouts. |
| category | character | Box-score section: `batting`, `pitching` or `fielding`. |
| source | character | How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
| espn_game_id | character | ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
| game_key | character | NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball\_\* tables. |
| game_date | character | Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
| location | character | Venue and city as stats.ncaa.org shows it. |
| attendance | integer | Reported attendance. |
| ip | character | Innings pitched, in baseball notation (`6.1` is 6 1/3). |
| er | character | Earned runs allowed. |
| so | character | Strikeouts: the batter's strikeouts on the batting line, the pitcher's strikeouts recorded on the pitching line. |
| bf | character | Batters faced by the pitcher. |
| 2b_a | character | Doubles allowed by the pitcher. |
| 3b_a | character | Triples allowed by the pitcher. |
| bk | character | Balks charged to the pitcher. |
| hr_a | character | Home runs allowed by the pitcher. |
| wp | character | Wild pitches charged to the pitcher. |
| hb | character | Batters hit by a pitch from this pitcher. |
| inh_run | character | Inherited runners on base when this relief pitcher entered. |
| inh_run_score | character | Inherited runners who subsequently scored. |
| sha | character | Sacrifice hits allowed by the pitcher. |
| sfa | character | Sacrifice flies allowed by the pitcher. |
| tuer | character | Team unearned runs scored while this pitcher was in the game. |
| pickoffs | character | Pickoffs. |
| po | character | Putouts recorded by the fielder. |
| a | character | Fielding assists credited to the player. |
| tc | character | Total chances for the fielder (putouts + assists + errors). |
| e | character | Errors charged to the fielder. |
| ci | character | Times the batter reached base on catcher's interference. |
| pb | character | Passed balls charged to the catcher. |
| sba | character | Stolen bases allowed while this catcher was behind the plate. |
| csb | character | Runners caught stealing while this catcher was behind the plate. |
| idp | character | Times the batter grounded into a double play. |
| tp | character | Triple plays the player took part in. |
| sbapct | character | Stolen-base success rate allowed by the catcher, as a PROPORTION on 0-1 (e.g. 0.625), not a percentage. |
| season | integer | Season (calendar year). |

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_player_stats(2020))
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
#> Warning: Column 1 ['contest_id'] of item 1 is length 0. This (and 10 others like it) has been filled with NA (NULL for list columns) to make each item uniform.
#> ── NCAA baseball player box scores from the SportsDataverse data repo ──
#> ℹ Data updated: 2026-11-30 23:15:59 UTC
#> # A tibble: 138,833 × 13
#>    contest_id team_id number name  position category source espn_game_id
#>    <chr>      <chr>   <chr>  <chr> <chr>    <chr>    <chr>  <chr>       
#>  1 NA         NA      NA     NA    NA       NA       NA     NA          
#>  2 NA         NA      NA     NA    NA       NA       NA     NA          
#>  3 NA         NA      NA     NA    NA       NA       NA     NA          
#>  4 NA         NA      NA     NA    NA       NA       NA     NA          
#>  5 NA         NA      NA     NA    NA       NA       NA     NA          
#>  6 NA         NA      NA     NA    NA       NA       NA     NA          
#>  7 NA         NA      NA     NA    NA       NA       NA     NA          
#>  8 NA         NA      NA     NA    NA       NA       NA     NA          
#>  9 NA         NA      NA     NA    NA       NA       NA     NA          
#> 10 NA         NA      NA     NA    NA       NA       NA     NA          
#> # ℹ 138,823 more rows
#> # ℹ 5 more variables: game_key <chr>, game_date <chr>, location <chr>,
#> #   attendance <int>, season <int>
# }
```
