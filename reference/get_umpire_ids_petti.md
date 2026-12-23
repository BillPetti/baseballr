# **(legacy) Load every MLB game's umpires and their MLBAM ids**

The old name of
[`load_umpire_ids()`](https://billpetti.github.io/baseballr/reference/load_umpire_ids.md);
use that instead.

## Usage

``` r
get_umpire_ids_petti(
  seasons = 2008:most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season. The
  default is every season since 2008. (Min: 1988) From March 1 until the
  first games are published, the new season has no file yet: the call
  warns about it and returns the other seasons.

- ...:

  Must be empty: a misspelled or positional argument is an error rather
  than silently ignored.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

Returns a `baseballr_data` tibble, newest game first:

|  |  |  |
|----|----|----|
| col_name | types | description |
| id | integer | MLBAM id of the umpire. |
| position | character | `HP`, `1B`, `2B`, `3B`, plus `LF` and `RF` in games with six umpires (most of the postseason, and tiebreakers). |
| name | character | Umpire name. |
| game_pk | integer | MLB game id. |
| game_date | IDate | Official date of the game. |
| season | integer | MLB season. |
| game_type | character | `R` regular season, `F` wild card, `D` division series, `L` league championship series, `W` World Series. |
