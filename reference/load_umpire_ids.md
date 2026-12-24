# **Load every MLB game's umpires and their MLBAM ids**

Who umpired each MLB game, and at which position: one row per umpire per
game, for regular-season and postseason games. It reads the
`mlb_officials` release of sportsdataverse-data, which is updated
through the season. sportsdataverse-py's `load_mlb_officials()` reads
the same files.

## Usage

``` r
load_umpire_ids(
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

## Details

- Join on `id`, not `name`: MLB sometimes changes how it spells a name.

- `game_date` is the official date of the game. To add the home-plate
  umpire to Statcast pitches, whose own `umpire` column is empty, keep
  the rows with `position == "HP"` and join them on `game_pk`.

- Each game has one crew. A postponed game lists the crew that worked
  it.

- Spring training, exhibition and All-Star games are not included.

- Before 2000, MLB often lists only part of a crew, and games it lists
  no umpires for have no rows.

## Examples

``` r
# \donttest{
  try(load_umpire_ids(2024))
#> ── MLB umpires from the SportsDataverse data repo ─── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-24 10:16:43 UTC
#> # A tibble: 9,973 × 7
#>        id position name           game_pk game_date  season game_type
#>     <int> <chr>    <chr>            <int> <IDate>     <int> <chr>    
#>  1 483919 HP       Mark Ripperger  775296 2024-10-30   2024 W        
#>  2 429805 1B       Todd Tichenor   775296 2024-10-30   2024 W        
#>  3 547380 2B       Carlos Torres   775296 2024-10-30   2024 W        
#>  4 427164 3B       Andy Fletcher   775296 2024-10-30   2024 W        
#>  5 427053 LF       Mark Carlson    775296 2024-10-30   2024 W        
#>  6 427139 RF       Doug Eddings    775296 2024-10-30   2024 W        
#>  7 427139 HP       Doug Eddings    775297 2024-10-29   2024 W        
#>  8 431232 1B       Chad Fairchild  775297 2024-10-29   2024 W        
#>  9 429805 2B       Todd Tichenor   775297 2024-10-29   2024 W        
#> 10 547380 3B       Carlos Torres   775297 2024-10-29   2024 W        
#> # ℹ 9,963 more rows
# }
```
