# **Load cleaned NCAA baseball play-by-play data from the baseballr data repo**

helper that loads multiple seasons from the data repo either into memory
or writes it into a db using some forwarded arguments in the dots

## Usage

``` r
load_ncaa_baseball_pbp(
  seasons = most_recent_ncaa_baseball_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit years associated with given NCAA college baseball
  seasons, or `TRUE` for every published season. (Min: 2013)

- ...:

  Additional arguments passed to an underlying function that writes the
  season data into a database.

- dbConnection:

  A `DBIConnection` object, as returned by

- tablename:

  The name of the schedule data table within the database

## Value

Returns a tibble

## Examples

``` r
# \donttest{
  try(load_ncaa_baseball_pbp(seasons = 2021))
#> ───────────────────────────────────────────────────── baseballr 2.1.0 ──
#> # A tibble: 1,684,731 × 37
#>    contest_id inning inning_top_bot batting    fielding   play_number
#>    <chr>       <int> <chr>          <chr>      <chr>            <int>
#>  1 2016109         1 top            Cincinnati Clemson              1
#>  2 2016109         1 top            Cincinnati Clemson              2
#>  3 2016109         1 top            Cincinnati Clemson              3
#>  4 2016109         1 top            Cincinnati Clemson              4
#>  5 2016109         1 bot            Clemson    Cincinnati           5
#>  6 2016109         1 bot            Clemson    Cincinnati           6
#>  7 2016109         1 bot            Clemson    Cincinnati           7
#>  8 2016109         2 top            Cincinnati Clemson              8
#>  9 2016109         2 top            Cincinnati Clemson              9
#> 10 2016109         2 top            Cincinnati Clemson             10
#> # ℹ 1,684,721 more rows
#> # ℹ 31 more variables: score_away <int>, score_home <int>,
#> #   batter <chr>, play_type <chr>, hit_trajectory <chr>,
#> #   fielded_position <chr>, is_hit <lgl>, is_out <lgl>,
#> #   strikeout_type <chr>, is_sacrifice <lgl>, sac_type <chr>,
#> #   is_double_play <lgl>, rbi <int>, count_balls <int>,
#> #   count_strikes <int>, pitch_sequence <chr>, error_position <chr>, …
# }
```
