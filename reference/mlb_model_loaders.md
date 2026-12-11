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
  (regular season games only from the next rebuild; the assets published
  before it also count spring training, exhibitions and the postseason)
  and `"postseason"` reads `{stem}_postseason_{season}` (wild card,
  division series, LCS and World Series), scored against the
  regular-season fit. Spring training, exhibitions and the All-Star Game
  are in neither. A season whose asset is not published yet is skipped
  with a warning; when no requested season is published the result is a
  tibble with no rows and no columns (sportsdataverse-py returns the
  documented columns with zero rows), so check
  [`nrow()`](https://rdrr.io/r/base/nrow.html) before using its columns.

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
  `load_mlb_catcher_framing()`: one row per catcher-season.

- `load_mlb_re24_matrix()`: one row per base-out state.
  `load_mlb_we_table()`: one row per game-state bucket.
  `load_mlb_wpa()`: one row per plate appearance.

## Examples

``` r
# \donttest{
  try(load_mlb_expected_stats(2024))
#> ── MLB expected stats data from the SportsDataverse data repo ──────────
#> ℹ Data updated: 2026-12-11 12:18:19 UTC
#> # A tibble: 1,777 × 9
#>    batter season    pa    ab  xwoba    xba   xslg  woba    ba
#>     <int>  <int> <int> <int>  <dbl>  <dbl>  <dbl> <dbl> <dbl>
#>  1 681044   2024     1     1 0      0      0      0     0    
#>  2 703202   2024     1     1 0      0      0      0     0    
#>  3 677341   2024     2     2 0.0363 0.0200 0.0211 0     0    
#>  4 643348   2024    15    11 0.187  0      0      0.187 0    
#>  5 676053   2024     3     3 0.3    0.333  0.333  0.3   0.333
#>  6 663979   2024     4     3 0.197  0.0280 0.0373 0.175 0    
#>  7 696145   2024     4     3 0.268  0.122  0.144  0.175 0    
#>  8 645801   2024    98    94 0.351  0.297  0.470  0.301 0.255
#>  9 687526   2024     1     1 0      0      0      0     0    
#> 10 642451   2024    33    30 0.232  0.159  0.260  0.233 0.167
#> # ℹ 1,767 more rows
  try(load_mlb_expected_stats(2024, season_type = "postseason"))
#> Warning: Failed to read
#> <https://github.com/sportsdataverse/sportsdataverse-data/releases/download/mlb_hitting_models/mlb_expected_stats_postseason_2024.rds>
#> after 1 attempt.
#> ! The result is incomplete: it is missing this file.
#> ✖ cannot open the connection to
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/mlb_hitting_models/mlb_expected_stats_postseason_2024.rds';
#>   cannot open URL
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/mlb_hitting_models/mlb_expected_stats_postseason_2024.rds':
#>   HTTP status was '404 Not Found'
#> ── MLB postseason expected stats data from the SportsDataverse data repo
#> ℹ Data updated: 2026-12-11 12:18:19 UTC
#> # A tibble: 0 × 0
# }
```
