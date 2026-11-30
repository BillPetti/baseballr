# **Load NCAA baseball rosters from the SportsDataverse data repo**

One row per player per team in a season, from the stats.ncaa.org team
rosters, published per season to the `ncaa_baseball_rosters` release tag
on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).

## Usage

``` r
load_ncaa_baseball_rosters(
  seasons = most_recent_ncaa_baseball_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.
  (Min: 2011)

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
| team_id | character | stats.ncaa.org team id for the season. |
| team_name | character | Team name with mascot. |
| player_id | character | stats.ncaa.org player id. |
| player_name | character | Player name. |
| jersey | character | Jersey number. |
| statcrew_jersey | character | StatCrew jersey number; present in the schema but entirely unpopulated in the published asset. |
| player_class | character | Class year as the feed reports it (Fr., So., Jr., Sr.); '—' when unreported. |
| position | character | Position the NCAA baseball feed reports for the player. |
| height | character | Height, feet-inches (e.g. `6-2`). |
| weight | integer | Weight in pounds; `NA` when the roster omits it. |
| hometown | character | Hometown, `City, ST`. |
| high_school | character | High school. |
| games_played | integer | Games played in the season. |
| games_started | integer | Games started in the season. |
| season | integer | Season (calendar year). |

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_rosters(2020))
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
#> Warning: Column 1 ['team_id'] of item 1 is length 0. This (and 10 others like it) has been filled with NA (NULL for list columns) to make each item uniform.
#> ── NCAA baseball rosters from the SportsDataverse data repo ────────────
#> ℹ Data updated: 2026-11-30 23:15:59 UTC
#> # A tibble: 10,432 × 15
#>    team_id team_name player_id player_name jersey statcrew_jersey
#>    <chr>   <chr>     <chr>     <chr>       <chr>  <chr>          
#>  1 NA      NA        NA        NA          NA     NA             
#>  2 NA      NA        NA        NA          NA     NA             
#>  3 NA      NA        NA        NA          NA     NA             
#>  4 NA      NA        NA        NA          NA     NA             
#>  5 NA      NA        NA        NA          NA     NA             
#>  6 NA      NA        NA        NA          NA     NA             
#>  7 NA      NA        NA        NA          NA     NA             
#>  8 NA      NA        NA        NA          NA     NA             
#>  9 NA      NA        NA        NA          NA     NA             
#> 10 NA      NA        NA        NA          NA     NA             
#> # ℹ 10,422 more rows
#> # ℹ 9 more variables: player_class <chr>, position <chr>, height <chr>,
#> #   weight <int>, hometown <chr>, high_school <chr>,
#> #   games_played <int>, games_started <int>, season <int>
# }
```
