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
#> Warning: Failed to read
#> <https://github.com/sportsdataverse/sportsdataverse-data/releases/download/ncaa_baseball_pbp/ncaa_baseball_pbp_2021.rds>
#> after 3 attempts.
#> ! The result is incomplete: it is missing this file.
#> ✖ cannot read from connection; cannot unserialize ALTVEC object of
#>   class 'arrow::array_large_string_vector' from package 'arrow';
#>   returning length zero vector; URL
#>   'https://release-assets.githubusercontent.com/github-production-release-asset/609614414/b3236922-0fa2-49bf-a5da-b1d93ed74f99?sp=r&sv=2018-11-09&sr=b&spr=https&se=2026-11-30T02%3A57%3A45Z&rscd=attachment%3B+filename%3Dncaa_baseball_pbp_2021.rds&rsct=application%2Foctet-stream&skoid=96c2d410-5711-43a1-aedd-ab1947aa7ab0&sktid=398a6654-997b-47e9-b12b-9515b896b4de&skt=2026-11-30T01%3A57%3A31Z&ske=2026-11-30T02%3A57%3A45Z&sks=b&skv=2018-11-09&sig=uzaAu%2BUhyx%2BZo9ASM%2BxXKcumUfA%2B2ArEb6LXZSunO3Q%3D&jwt=eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9.eyJpc3MiOiJnaXRodWIuY29tIiwiYXVkIjoicmVsZWFzZS1hc3NldHMuZ2l0aHVidXNlcmNvbnRlbnQuY29tIiwia2V5Ijoia2V5MSIsImV4cCI6MTc5NjAwNTk2NywibmJmIjoxNzk2MDA0MTY3LCJwYXRoIjoicmVsZWFzZWFzc2V0cHJvZHVjdGlvbi5ibG9iLmNvcmUud2luZG93cy5uZXQifQ.bUJis4FzWRTU39a4c1WJu3LO84vyhztiJFYTEQ7wXMc&response-content-disposition=attachment%3B%20filename%3Dncaa_baseball_pbp_2021.rds&response-content-type=application%2Foctet-stream':
#>   Timeout of 150 seconds was reached
#> ───────────────────────────────────────────────────── baseballr 2.1.0 ──
#> # A tibble: 0 × 0
# }
```
