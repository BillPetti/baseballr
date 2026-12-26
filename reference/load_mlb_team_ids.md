# **Load every major league team's id in each source**

One row per team and season since 1871, with the ids that the Lahman
Baseball Database, Baseball-Reference, Retrosheet, MLB and ESPN use for
the team. It is built from the `teams` table of
[`load_lahman()`](https://billpetti.github.io/baseballr/reference/load_lahman.md),
so it needs the arrow package.

## Usage

``` r
load_mlb_team_ids(
  seasons = NULL,
  league = NULL,
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit years to keep. `NULL` (the default) and `TRUE`
  keep every season.

- league:

  The league or leagues to keep, as Lahman writes them: `"AL"`, `"NL"`,
  or an older or Negro League such as `"FL"` or `"NNL"`. `NULL` (the
  default) keeps every league.

- ...:

  These dots are for future extensions and must be empty.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble, or `NULL`, invisibly, when the rows were
written to `dbConnection`. If the file cannot be read, a warning gives
the reason and the tibble is empty.

|  |  |  |
|----|----|----|
| col_name | types | description |
| year_id | integer | Season (year). |
| lg_id | character | League. |
| team_id | character | Lahman team id that season. |
| franch_id | character | Lahman franchise id, the same through moves and renames. |
| name | character | Team name that season. |
| team_id_br | character | Team id Baseball-Reference uses. |
| team_id_retro | character | Team id Retrosheet uses. |
| mlb_team_id | integer | MLB Stats API and Statcast id of the club the franchise is now. |
| espn_team_id | integer | ESPN id of the club the franchise is now. |

## Details

`mlb_team_id` and `espn_team_id` belong to the club the franchise is
today: the 1957 Brooklyn Dodgers carry the ids of the Los Angeles
Dodgers. They are `NA` for a franchise that folded.

`year_id` and `team_id` join onto the tables of
[`load_lahman()`](https://billpetti.github.io/baseballr/reference/load_lahman.md),
and `team_id_retro` onto those of
[`load_mlb_retrosheet()`](https://billpetti.github.io/baseballr/reference/load_mlb_retrosheet.md).

`lg_id` is the text `"NA"` for the National Association (1871 to 1875).
That is a league, not a missing value.

### License

The Lahman Baseball Database is copyright 1996-2025 by SABR, via
generous donation from Sean Lahman, and licensed under a [Creative
Commons Attribution-ShareAlike 3.0 Unported
License](https://creativecommons.org/licenses/by-sa/3.0/). Source:
<https://sabr.org/lahman-database/>. Credit SABR when you use it, and
share anything you adapt from the data under the same license. The
package's own license does not cover this data.

## Examples

``` r
# \donttest{
  try(load_mlb_team_ids(2025))
#> ── MLB team ids, from the Lahman Baseball Database (SABR, CC BY-SA 3.0) 
#> ℹ Data updated: 2026-12-26 09:52:43 UTC
#> # A tibble: 30 × 9
#>    year_id lg_id team_id franch_id name         team_id_br team_id_retro
#>      <int> <chr> <chr>   <chr>     <chr>        <chr>      <chr>        
#>  1    2025 NL    ARI     ARI       Arizona Dia… ARI        ARI          
#>  2    2025 AL    ATH     OAK       Athletics    ATH        ATH          
#>  3    2025 NL    ATL     ATL       Atlanta Bra… ATL        ATL          
#>  4    2025 AL    BAL     BAL       Baltimore O… BAL        BAL          
#>  5    2025 AL    BOS     BOS       Boston Red … BOS        BOS          
#>  6    2025 AL    CHA     CHW       Chicago Whi… CHW        CHA          
#>  7    2025 NL    CHN     CHC       Chicago Cubs CHC        CHN          
#>  8    2025 NL    CIN     CIN       Cincinnati … CIN        CIN          
#>  9    2025 AL    CLE     CLE       Cleveland G… CLE        CLE          
#> 10    2025 NL    COL     COL       Colorado Ro… COL        COL          
#> # ℹ 20 more rows
#> # ℹ 2 more variables: mlb_team_id <int>, espn_team_id <int>
# }
```
