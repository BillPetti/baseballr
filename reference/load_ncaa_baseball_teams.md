# **Load cleaned NCAA men's college baseball teams from the baseballr data repo**

Loads NCAA baseball teams, either into memory or into a database through
the forwarded arguments. It has two modes:

- `seasons = NULL` (the default): the all-years team lookup from the
  baseballr-data repository (`ncaa/teams_info/ncaa_team_lookup.rds`),
  one row per team per year with its stats.ncaa.org season ids,
  conference and division. This is what the loader always returned.

- `seasons` given: one row per team per season from the per-season
  `ncaa_baseball_teams` release on the [sportsdataverse-data
  releases](https://github.com/sportsdataverse/sportsdataverse-data/releases),
  the same files sportsdataverse-py's `load_ncaa_baseball_teams()`
  reads.

## Usage

``` r
load_ncaa_baseball_teams(
  seasons = NULL,
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  `NULL` for the all-years lookup, or a vector of 4-digit seasons (or
  `TRUE` for every published season) to read the per-season release.
  (Min: 2011)

- ...:

  Additional arguments passed to an underlying function that writes the
  season data into a database.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble. With `seasons = NULL`:

|                |           |                                               |
|----------------|-----------|-----------------------------------------------|
| col_name       | types     | description                                   |
| team_id        | numeric   | stats.ncaa.org team (school) id.              |
| team_name      | character | Team name.                                    |
| team_url       | character | stats.ncaa.org team page path for the season. |
| conference_id  | numeric   | stats.ncaa.org conference id.                 |
| conference     | character | Conference name.                              |
| division       | numeric   | NCAA division (1, 2 or 3).                    |
| year           | numeric   | Season.                                       |
| season_id      | numeric   | stats.ncaa.org season id.                     |
| season_team_id | numeric   | stats.ncaa.org team id for that season.       |

With `seasons` given:

|  |  |  |
|----|----|----|
| col_name | types | description |
| team_id | character | stats.ncaa.org team id for that season (the lookup's `season_team_id`), as a string. |
| team_name | character | Team name. |
| division | integer | NCAA division (1, 2 or 3). |
| season | integer | Season. |

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_teams())
#> ── NCAA Baseball Teams Information from baseballr data repository ──────
#> ℹ Data updated: 2026-05-30 01:50:36 UTC
#> # A tibble: 15,928 × 9
#>    team_id team_name    team_url conference_id conference division  year
#>      <dbl> <chr>        <chr>            <dbl> <chr>         <dbl> <dbl>
#>  1   26172 A&M-Corpus … /teams/…           914 Southland         1  2026
#>  2   26172 A&M-Corpus … /teams/…           914 Southland         1  2025
#>  3   26172 A&M-Corpus … /team/2…           914 Southland         1  2024
#>  4   26172 A&M-Corpus … /team/2…           914 Southland         1  2023
#>  5   26172 A&M-Corpus … /team/2…           914 Southland         1  2022
#>  6   26172 A&M-Corpus … /team/2…           914 Southland         1  2021
#>  7   26172 A&M-Corpus … /team/2…           914 Southland         1  2020
#>  8   26172 A&M-Corpus … /team/2…           914 Southland         1  2019
#>  9   26172 A&M-Corpus … /team/2…           914 Southland         1  2018
#> 10   26172 A&M-Corpus … /team/2…           914 Southland         1  2017
#> # ℹ 15,918 more rows
#> # ℹ 2 more variables: season_id <dbl>, season_team_id <dbl>
  try(load_ncaa_baseball_teams(seasons = 2024))
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: cannot unserialize ALTVEC object of class 'arrow::array_large_string_vector' from package 'arrow'; returning length zero vector
#> Warning: Column 1 ['team_id'] of item 1 is length 0. This (and 1 other like it) has been filled with NA (NULL for list columns) to make each item uniform.
#> ── NCAA baseball teams from the SportsDataverse data repo ──────────────
#> ℹ Data updated: 2026-11-30 23:16:08 UTC
#> # A tibble: 946 × 4
#>    team_id team_name division season
#>    <chr>   <chr>        <int>  <int>
#>  1 NA      NA               1   2024
#>  2 NA      NA               1   2024
#>  3 NA      NA               1   2024
#>  4 NA      NA               1   2024
#>  5 NA      NA               1   2024
#>  6 NA      NA               1   2024
#>  7 NA      NA               1   2024
#>  8 NA      NA               1   2024
#>  9 NA      NA               1   2024
#> 10 NA      NA               1   2024
#> # ℹ 936 more rows
# }
```
