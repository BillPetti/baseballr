# **Load MLB team aliases from the SportsDataverse data repo**

Every id and name another source (CBS, Fox, MLB, Yahoo) uses for an MLB
team, keyed on the ESPN team id, with the seasons the source shows it on
that team. One season-less file in the `mlb_groups` release tag on the
[sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases),
published by
[sdv-reference-data](https://github.com/sportsdataverse/sdv-reference-data).

A source id means something only within its source (Fox 25 is not ESPN
25), so filter on `source` before joining on `source_id`. `team_id` is
character, like the other group tables; cast it before joining to an
integer ESPN team id.

## Usage

``` r
load_mlb_team_aliases(..., dbConnection = NULL, tablename = NULL)
```

## Arguments

- ...:

  Additional arguments passed to an underlying function that writes the
  data into a database.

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
| league | character | League key (`mlb`). |
| team_id | character | ESPN team id the alias points to, as a string; the same id as `team_id` in [`load_mlb_team_group_seasons()`](https://billpetti.github.io/baseballr/reference/load_mlb_team_group_seasons.md). |
| team_id_source | character | Source of `team_id` (`espn`). |
| source | character | Provider that uses this id or name (`cbs`, `fox`, `mlb`, `yahoo`). |
| source_id | character | The source's own id for the team; `NA` for a name-only row. |
| id_kind | character | `team` when `source_id` is the source's id for this sport's team, `school` when it is one id for every sport of a school. |
| name_kind | character | Kind of label in `value`: `name` or `abbreviation`; `NA` when the row carries only an id. |
| value | character | The name or abbreviation. |
| valid_from | integer | First season the source shows it on that team (inclusive); `NA` for an undated curated map. |
| valid_to | integer | Last season the source shows it on that team (inclusive); `NA` for an undated curated map. |
| match_method | character | How the row was tied to the ESPN team (e.g. `deterministic`, `crosswalk`, `curated`, `exact_name`). |
| evidence | character | The release asset or sdv-reference-data file the row came from. |

## Examples

``` r
# \donttest{
  try(load_mlb_team_aliases())
#> ── MLB team aliases from the SportsDataverse data repo ─────────────────
#> ℹ Data updated: 2026-12-11 12:17:26 UTC
#> # A tibble: 289 × 12
#>    league team_id team_id_source source source_id id_kind name_kind   
#>    <chr>  <chr>   <chr>          <chr>  <chr>     <chr>   <chr>       
#>  1 mlb    1       espn           cbs    302       team    abbreviation
#>  2 mlb    1       espn           cbs    302       team    name        
#>  3 mlb    1       espn           fox    1         team    abbreviation
#>  4 mlb    1       espn           fox    1         team    name        
#>  5 mlb    1       espn           mlb    110       team    NA          
#>  6 mlb    1       espn           yahoo  mlb.t.1   team    abbreviation
#>  7 mlb    1       espn           yahoo  mlb.t.1   team    name        
#>  8 mlb    10      espn           cbs    310       team    abbreviation
#>  9 mlb    10      espn           cbs    310       team    name        
#> 10 mlb    10      espn           fox    6         team    abbreviation
#> # ℹ 279 more rows
#> # ℹ 5 more variables: value <chr>, valid_from <int>, valid_to <int>,
#> #   match_method <chr>, evidence <chr>
# }
```
