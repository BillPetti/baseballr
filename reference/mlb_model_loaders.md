# **Load pre-computed MLB model datasets from the SportsDataverse data repo**

Season-level loaders for the modeled MLB datasets published on the
[sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases),
mirroring sportsdataverse-py's `load_mlb_*` loader surface:

- `load_mlb_expected_stats()` / `load_mlb_expected_hr()` /
  `load_mlb_batter_projection()` – hitting models (xBA/xwOBA-style
  expected stats, expected home runs, and blended batter projections).

- `load_mlb_stuff_plus()` / `load_mlb_command_plus()` /
  `load_mlb_xera()` – pitching models (Stuff+, Command+, and expected
  ERA).

- `load_mlb_oaa()` / `load_mlb_catcher_framing()` – fielding models
  (outs above average and catcher framing runs).

- `load_mlb_re24_matrix()` / `load_mlb_we_table()` / `load_mlb_wpa()` –
  game-state references (run-expectancy matrix, win-expectancy table,
  and per-play win probability added).

[`load_mlb_leverage_index()`](https://billpetti.github.io/baseballr/reference/load_mlb_leverage_index.md)
and
[`load_mlb_oaa_direction()`](https://billpetti.github.io/baseballr/reference/load_mlb_oaa_direction.md)
load two more tables from these tags and document their columns on their
own pages.

Coverage starts in 2015 (2016 for `load_mlb_batter_projection()`) and
runs through the most recent season.

## Usage

``` r
load_mlb_expected_stats(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_expected_hr(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_batter_projection(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_stuff_plus(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_command_plus(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_xera(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_oaa(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_catcher_framing(
  seasons = most_recent_mlb_season(),
  ...,
  season_type = "regular",
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_re24_matrix(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_we_table(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)

load_mlb_wpa(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.

- ...:

  Must be empty: a misspelled or positional argument is an error rather
  than silently ignored.

- season_type:

  `"regular"` (default) or `"postseason"`. Every table except
  `load_mlb_batter_projection()` and the game-state references is
  published per season type: `"regular"` reads `{stem}_{season}`
  (regular season games only) and `"postseason"` reads
  `{stem}_postseason_{season}` (wild card, division series, LCS and
  World Series), scored against the regular-season fit. Spring training,
  exhibitions and the All-Star Game are in neither. A season whose asset
  is not published yet is skipped with a warning; when no requested
  season is published the result is a tibble with no rows and no columns
  (sportsdataverse-py returns the documented columns with zero rows), so
  check [`nrow()`](https://rdrr.io/r/base/nrow.html) before using its
  columns.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble. The row grain depends on the dataset:

- `load_mlb_expected_stats()`, `load_mlb_expected_hr()`: one row per
  batter-season. `load_mlb_batter_projection()`: one row per batter per
  target season.

- `load_mlb_xera()`: one row per qualifying pitcher-season.
  `load_mlb_stuff_plus()`: one row per (pitcher, pitch type, season).
  `load_mlb_command_plus()`: one row per pitcher-season.

- `load_mlb_oaa()`: one row per (fielder, position, season).
  `load_mlb_catcher_framing()`: one row per catcher-season, with
  `abs_era` (logical) `TRUE` from 2026, when ball-strike challenges
  began.

- `load_mlb_re24_matrix()`: one row per base-out state.
  `load_mlb_we_table()`: one row per game-state bucket, keyed by
  `inning_capped`, `half`, `base_state`, `outs_start`,
  `score_diff_bucket` and `scheduled_innings`; `inning_capped` 10 is
  every inning past the scheduled ones, and `scheduled_innings` is 7 for
  most doubleheader games of 2020 and 2021 and 9 otherwise. Files
  downloaded before the December 2026 rebuild mix extra innings with the
  9th and have no `scheduled_innings`. `load_mlb_wpa()`: one row per
  plate appearance.

## Examples

``` r
# \donttest{
  try(load_mlb_expected_stats(2024))
#> ── MLB expected stats data from the SportsDataverse data repo ──────────
#> ℹ Data updated: 2026-12-30 06:58:44 UTC
#> # A tibble: 651 × 9
#>    batter season    pa    ab xwoba   xba  xslg  woba     ba
#>     <int>  <int> <int> <int> <dbl> <dbl> <dbl> <dbl>  <dbl>
#>  1 613564   2024    30    28 0.286 0.216 0.366 0.232 0.179 
#>  2 672820   2024   369   351 0.332 0.282 0.435 0.285 0.254 
#>  3 676391   2024   452   434 0.293 0.250 0.377 0.319 0.263 
#>  4 682988   2024    49    45 0.225 0.146 0.270 0.238 0.156 
#>  5 666158   2024   489   441 0.321 0.248 0.381 0.320 0.249 
#>  6 671732   2024   451   412 0.345 0.259 0.461 0.349 0.262 
#>  7 669364   2024   304   266 0.312 0.253 0.327 0.372 0.327 
#>  8 607054   2024    26    22 0.245 0.181 0.210 0.115 0.0455
#>  9 596115   2024   106    94 0.275 0.201 0.318 0.328 0.255 
#> 10 592696   2024   321   299 0.270 0.213 0.349 0.235 0.174 
#> # ℹ 641 more rows
  try(load_mlb_expected_stats(2024, season_type = "postseason"))
#> ── MLB postseason expected stats data from the SportsDataverse data repo
#> ℹ Data updated: 2026-12-30 06:58:44 UTC
#> # A tibble: 148 × 9
#>    batter season    pa    ab  xwoba    xba   xslg  woba    ba
#>     <int>  <int> <int> <int>  <dbl>  <dbl>  <dbl> <dbl> <dbl>
#>  1 666158   2024    43    34 0.323  0.216  0.377  0.263 0.176
#>  2 665828   2024     9     6 0.337  0.148  0.196  0.372 0.167
#>  3 572138   2024     2     2 0.391  0.277  0.645  0.45  0    
#>  4 683011   2024    59    49 0.415  0.330  0.496  0.363 0.286
#>  5 669221   2024     3     3 0.0676 0.0610 0.0698 0     0    
#>  6 669003   2024     5     4 0.525  0.336  0.814  0.54  0.25 
#>  7 519203   2024    38    30 0.304  0.221  0.288  0.326 0.267
#>  8 669242   2024    67    61 0.320  0.278  0.384  0.384 0.328
#>  9 681082   2024    13    11 0.233  0.149  0.175  0.3   0.182
#> 10 686217   2024    11    11 0.425  0.342  0.621  0.459 0.364
#> # ℹ 138 more rows
# }
```
