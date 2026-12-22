# **Load cleaned NCAA baseball schedule from the baseballr data repo**

helper that loads multiple seasons from the data repo either into memory
or writes it into a db using some forwarded arguments in the dots

## Usage

``` r
load_ncaa_baseball_schedule(
  seasons = most_recent_ncaa_baseball_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit years associated with given NCAA college baseball
  seasons, or `TRUE` for every published season. (Min: 2011)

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
  try(load_ncaa_baseball_schedule(seasons = 2022))
#> ───────────────────────────────────────────────────── baseballr 2.1.0 ──
#> # A tibble: 45,038 × 14
#>    team_id team_name       date  game_number opponent_id opponent result
#>    <chr>   <chr>           <chr>       <int> <chr>       <chr>    <chr> 
#>  1 526274  Tarleton St. T… 02/1…          NA 526283      UTSA     L 5-21
#>  2 526274  Tarleton St. T… 02/1…          NA 526283      UTSA     L 8-12
#>  3 526274  Tarleton St. T… 02/2…          NA 526283      UTSA     W 12-1
#>  4 526274  Tarleton St. T… 02/2…          NA 526328      UIW      W 1-0 
#>  5 526274  Tarleton St. T… 02/2…           1 526402      Eastern… L 3-13
#>  6 526274  Tarleton St. T… 02/2…           2 526402      Eastern… L 1-3 
#>  7 526274  Tarleton St. T… 02/2…          NA 526402      Eastern… W 8-3 
#>  8 526274  Tarleton St. T… 03/0…          NA 526301      Washing… L 8-9 
#>  9 526274  Tarleton St. T… 03/0…          NA 526478      @ Misso… L 5-6 
#> 10 526274  Tarleton St. T… 03/0…          NA 526478      @ Misso… L 1-9 
#> # ℹ 45,028 more rows
#> # ℹ 7 more variables: outcome <chr>, team_score <int>,
#> #   opponent_score <int>, contest_id <chr>, attendance <int>,
#> #   division <int>, season <int>
# }
```
