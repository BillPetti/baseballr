# **Load MLB outs above average by direction from the SportsDataverse data repo**

[`load_mlb_oaa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
split by the direction the fielder moved to the ball: one row per
(fielder, position, direction, season), with direction `in`, `back` or
`lateral`. The split re-groups the same scored balls in play (it is not
a re-fit), so a fielder-position's rows (up to three) sum to its
[`load_mlb_oaa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
value and opportunities for the same `season_type`. Published to the
`mlb_fielding_models` release tag on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
The producer builds it for every season from 2015, alongside
[`load_mlb_oaa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md);
a season whose asset is not published yet comes back empty with a
warning.

## Usage

``` r
load_mlb_oaa_direction(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.
  (Min: 2015)

- ...:

  Must be empty: a misspelled or positional argument is an error rather
  than silently ignored.

- season_type:

  `"regular"` (default) reads `mlb_oaa_direction_{season}`;
  `"postseason"` reads `mlb_oaa_direction_postseason_{season}`, the
  postseason balls in play scored against the regular-season fit.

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
| fielder_id | character | MLBAM player id of the fielder, as a string (as in [`load_mlb_oaa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)). |
| position | integer | Responsible fielding position (Savant `hit_location`, 2 = catcher ... 9 = right field); balls the pitcher fields are not scored. |
| direction | character | Direction the fielder moved to the ball: `in`, `back` or `lateral`. |
| opportunities | integer | Scored balls in play in that direction. |
| oaa | numeric | Outs above average on those balls in play. |
| season | integer | Season. |

## Examples

``` r
# \donttest{
  try(load_mlb_oaa_direction(2026))
#> ── MLB outs above average by direction from the SportsDataverse data rep
#> ℹ Data updated: 2026-12-24 00:43:02 UTC
#> # A tibble: 3,510 × 6
#>    fielder_id position direction opportunities   oaa season
#>    <chr>         <int> <chr>             <int> <dbl>  <int>
#>  1 691718            8 lateral             294  17.8   2026
#>  2 670764            6 in                  169  15.2   2026
#>  3 681624            8 lateral             257  14.5   2026
#>  4 671739            8 lateral             233  13.2   2026
#>  5 682998            9 back                205  12.7   2026
#>  6 695734            7 back                143  12.4   2026
#>  7 608324            5 in                  181  11.9   2026
#>  8 701358            9 back                170  11.6   2026
#>  9 664023            7 back                158  11.5   2026
#> 10 641355            7 lateral             142  10.9   2026
#> # ℹ 3,500 more rows
# }
```
