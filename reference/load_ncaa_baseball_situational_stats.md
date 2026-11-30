# **Load NCAA baseball situational stats from the SportsDataverse data repo**

One row per player per box-score section of every NCAA Division I
baseball game in a season, with the situational splits (runners on, with
two outs, leading off and so on) from the stats.ncaa.org box scores,
published per season to the `ncaa_baseball_situational_stats` release
tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).

## Usage

``` r
load_ncaa_baseball_situational_stats(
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
| team_seq | integer | Side indicator for the row: 0 and 1 distinguish the two teams in the contest. |
| player | character | Player name, `Last, First`. |
| position | character | Position the NCAA baseball feed reports for the player. |
| with_runrs | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – plate appearances with runners on base. |
| hits_scorepos | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – at-bats with runners in scoring position. |
| vs_lhp | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – batting against left-handed pitching. |
| vs_rhp | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – batting against right-handed pitching. |
| leadoff_pct | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – leadoff batters reaching base; despite the name it is a pair string, not a percentage. |
| rbi3rd | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – chances to drive in a runner from third. |
| h_pinchit | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – pinch-hitting appearances. |
| adv_ops | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – advancing-opportunity situations. |
| with_2_outs | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – plate appearances with two outs. |
| with_runrs2 | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – secondary runners-on split emitted by the feed. |
| with_scorepos2 | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – secondary runners-in-scoring-position split emitted by the feed. |
| bases_empty | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – plate appearances with the bases empty. |
| bases_loaded | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – plate appearances with the bases loaded. |
| category | character | Box-score section: `batting`, `pitching` or `fielding`. |
| source | character | How the row was collected (`capture`: parsed from a stored stats.ncaa.org page). |
| espn_game_id | character | ESPN event id of the same game, from the SportsDataverse NCAA-to-ESPN crosswalk; `NA` when the game is not matched. |
| game_key | character | NCAA contest identifier for the game the row belongs to; the join key to the other ncaa_baseball\_\* tables. |
| game_date | character | Game date as stats.ncaa.org shows it (`MM/DD/YYYY`, with the start time or `TBA`). |
| location | character | Venue and city as stats.ncaa.org shows it. |
| attendance | integer | Reported attendance. |
| runners | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – plate appearances with runners on base. |
| vs_lhb | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – pitching against left-handed batters. |
| with_2outs | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – two-out split under the feed's second, unpunctuated key (distinct column from with_2_outs). |
| emtpy | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – bases-empty split under the upstream feed's misspelled key ('emtpy', sic). |
| with_scorepos | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – plate appearances with runners in scoring position. |
| with_runners2 | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – secondary runners-on split emitted by the feed alongside with_runrs2. |
| vs_rhb | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – pitching against right-handed batters. |
| field_pct | character | Situational split as a 'successes-opportunities' pair string (e.g. '5-13'), not a numeric rate – fielding chances handled cleanly; despite the name it is a pair string, not a fielding percentage. |
| season | integer | Season (calendar year). |

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_situational_stats(2020))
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
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: Column 1 ['contest_id'] of item 1 is length 0. This (and 29 others like it) has been filled with NA (NULL for list columns) to make each item uniform.
#> ── NCAA baseball situational stats from the SportsDataverse data repo ──
#> ℹ Data updated: 2026-11-30 23:16:02 UTC
#> # A tibble: 171,367 × 33
#>    contest_id team_seq player position with_runrs hits_scorepos vs_lhp
#>    <chr>         <int> <chr>  <chr>    <chr>      <chr>         <chr> 
#>  1 NA                0 NA     NA       NA         NA            NA    
#>  2 NA                0 NA     NA       NA         NA            NA    
#>  3 NA                0 NA     NA       NA         NA            NA    
#>  4 NA                0 NA     NA       NA         NA            NA    
#>  5 NA                0 NA     NA       NA         NA            NA    
#>  6 NA                0 NA     NA       NA         NA            NA    
#>  7 NA                0 NA     NA       NA         NA            NA    
#>  8 NA                0 NA     NA       NA         NA            NA    
#>  9 NA                0 NA     NA       NA         NA            NA    
#> 10 NA                0 NA     NA       NA         NA            NA    
#> # ℹ 171,357 more rows
#> # ℹ 26 more variables: vs_rhp <chr>, leadoff_pct <chr>, rbi3rd <chr>,
#> #   h_pinchit <chr>, adv_ops <chr>, with_2_outs <chr>,
#> #   with_runrs2 <chr>, with_scorepos2 <chr>, bases_empty <chr>,
#> #   bases_loaded <chr>, category <chr>, source <chr>,
#> #   espn_game_id <chr>, game_key <chr>, game_date <chr>,
#> #   location <chr>, attendance <int>, runners <chr>, vs_lhb <chr>, …
# }
```
