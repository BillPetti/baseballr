# **Load MLB play-by-play (one row per plate appearance) from the SportsDataverse data repo**

One row per plate appearance of every MLB game in a season, from the MLB
Stats API game feed, published per season to the `mlb_pbp` release tag
on the [sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
`game_pk` and `at_bat_index` join it to
[`load_mlb_pitches()`](https://billpetti.github.io/baseballr/reference/load_mlb_pitches.md)
and
[`load_mlb_runners()`](https://billpetti.github.io/baseballr/reference/load_mlb_runners.md);
`game_pk` joins it to
[`load_mlb_schedule()`](https://billpetti.github.io/baseballr/reference/load_mlb_schedule.md).

## Usage

``` r
load_mlb_pbp(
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
| at_bat_index | integer | Zero-based index of the plate appearance within the game; joins to mlb_pitches and mlb_runners. |
| inning | integer | Inning number, counting from 1; extra innings continue the sequence. |
| half_inning | character | `top` or `bottom`. |
| batter_id | integer | statsapi person id of the batter. |
| pitcher_id | integer | statsapi person id of the pitcher. |
| event_type | character | Machine-readable plate-appearance outcome (e.g. `single`, `strikeout`, `field_out`). |
| event | character | Human-readable outcome of the plate appearance. |
| description | character | Narrative text for the plate appearance. |
| rbi | integer | Runs batted in credited to this plate appearance. |
| away_score | integer | Away score AFTER the plate appearance. |
| home_score | integer | Home score AFTER the plate appearance. |
| is_scoring_play | logical | Whether the plate appearance scored a run. |
| outs | integer | Outs recorded after the plate appearance. |
| start_time | character | UTC timestamp when the plate appearance began; null in older seasons. |
| end_time | character | UTC timestamp when the plate appearance ended; null in older seasons. |
| post_on_first_id | integer | Person id on first base after the plate appearance; null when unoccupied. |
| post_on_second_id | integer | Person id on second base after the plate appearance; null when unoccupied. |
| post_on_third_id | integer | Person id on third base after the plate appearance; null when unoccupied. |
| game_type | character | `R` regular season; `F` wild card, `D` division series, `L` league championship series, `W` World Series. |

## Examples

``` r
# \donttest{
  try(load_mlb_pbp(2020))
#> ── MLB play-by-play from the SportsDataverse data repo ─────────────────
#> ℹ Data updated: 2026-12-26 09:52:31 UTC
#> # A tibble: 70,667 × 20
#>    game_pk at_bat_index inning half_inning batter_id pitcher_id
#>      <int>        <int>  <int> <chr>           <int>      <int>
#>  1  630099            0      1 top            641658     592662
#>  2  630099            1      1 top            596115     592662
#>  3  630099            2      1 top            571448     592662
#>  4  630099            3      1 top            453568     592662
#>  5  630099            4      1 top            658069     592662
#>  6  630099            5      1 top            553869     592662
#>  7  630099            6      1 bottom         594777     592351
#>  8  630099            7      1 bottom         606466     592351
#>  9  630099            8      1 bottom         516782     592351
#> 10  630099            9      2 top            663898     592662
#> # ℹ 70,657 more rows
#> # ℹ 14 more variables: event_type <chr>, event <chr>,
#> #   description <chr>, rbi <int>, away_score <int>, home_score <int>,
#> #   is_scoring_play <lgl>, outs <int>, start_time <chr>,
#> #   end_time <chr>, post_on_first_id <int>, post_on_second_id <int>,
#> #   post_on_third_id <int>, game_type <chr>
# }
```
