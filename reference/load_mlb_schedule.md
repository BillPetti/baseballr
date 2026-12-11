# **Load the MLB schedule from the SportsDataverse data repo**

One row per scheduled MLB game in a season (spring training, exhibition,
regular season and postseason, including cancelled and postponed games),
from the MLB Stats API schedule, published per season to the
`mlb_schedules` release tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).

## Usage

``` r
load_mlb_schedule(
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
| game_date | character | Official game date (YYYY-MM-DD, local to the venue). |
| game_datetime | character | Scheduled first-pitch time as an ISO-8601 UTC timestamp string (e.g. `2024-02-22T20:10:00Z`). |
| season | integer | MLB season year the game belongs to (the asset's season). |
| game_type | character | statsapi game-type code (`R` regular season, `S` spring training, `E` exhibition, `A` All-Star, `F`/`D`/`L`/`W` wild card / division series / LCS / World Series). |
| status_code | character | MLB Stats API status code: `F*` final (`FO`, `FR`, `FG` a game completed early), `C*` cancelled, `D*` postponed. |
| detailed_state | character | Detailed game status (e.g. `Final`, `Completed Early`, `Postponed`, `Cancelled`). |
| abstract_state | character | Coarse game state (`Preview`, `Live` or `Final`). |
| home_team_id | integer | MLB Stats API team id of the home team. |
| home_team_name | character | Home team name. |
| home_score | integer | Home team's final run total (null for a game not yet played). |
| away_team_id | integer | MLB Stats API team id of the away team. |
| away_team_name | character | Away team name. |
| away_score | integer | Away team's final run total (null for a game not yet played). |
| venue_id | integer | MLB Stats API venue id. |
| venue_name | character | Venue name. |
| double_header | character | `Y` when the game is part of a doubleheader, `N` otherwise. |
| game_number | integer | Game number within the day for the teams (2 for the second game of a doubleheader). |
| series_description | character | Series or phase of the season (e.g. `Spring Training`, `Regular Season`, `AL Wild Card Series`). |

## Examples

``` r
# \donttest{
  try(load_mlb_schedule(2020))
#> ── MLB schedule from the SportsDataverse data repo ── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-11 12:17:22 UTC
#> # A tibble: 1,375 × 19
#>    game_pk game_date  game_datetime        season game_type status_code
#>      <int> <chr>      <chr>                 <int> <chr>     <chr>      
#>  1  607243 2020-02-21 2020-02-21T18:05:00Z   2020 E         FO         
#>  2  607244 2020-02-21 2020-02-21T18:05:00Z   2020 E         F          
#>  3  611068 2020-02-21 2020-02-21T20:05:00Z   2020 S         F          
#>  4  607184 2020-02-21 2020-02-21T23:05:00Z   2020 E         FO         
#>  5  606181 2020-02-22 2020-02-22T18:05:00Z   2020 S         F          
#>  6  604055 2020-02-22 2020-02-22T18:05:00Z   2020 S         F          
#>  7  605795 2020-02-22 2020-02-22T18:05:00Z   2020 S         F          
#>  8  604634 2020-02-22 2020-02-22T18:05:00Z   2020 S         FT         
#>  9  603860 2020-02-22 2020-02-22T18:05:00Z   2020 S         F          
#> 10  605503 2020-02-22 2020-02-22T18:05:00Z   2020 S         F          
#> # ℹ 1,365 more rows
#> # ℹ 13 more variables: detailed_state <chr>, abstract_state <chr>,
#> #   home_team_id <int>, home_team_name <chr>, home_score <int>,
#> #   away_team_id <int>, away_team_name <chr>, away_score <int>,
#> #   venue_id <int>, venue_name <chr>, double_header <chr>,
#> #   game_number <int>, series_description <chr>
# }
```
