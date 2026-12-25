# **Load a Retrosheet table**

Game logs, box scores, play-by-play, rosters, schedules and reference
tables from [Retrosheet](https://www.retrosheet.org), for major league
games since 1871, the Negro Leagues included. It reads the
[`mlb_retrosheet`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/mlb_retrosheet)
release of sportsdataverse-data. Needs the arrow package.

*The information used here was obtained free of charge from and is
copyrighted by Retrosheet. Interested parties may contact Retrosheet at
"www.retrosheet.org".* Retrosheet asks that this notice appear
prominently on anything you build from its data.

## Usage

``` r
load_mlb_retrosheet(
  table,
  seasons = NULL,
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- table:

  Name of the table, one of those listed under *Tables* below, e.g.
  `"game_logs"`.

- seasons:

  A vector of 4-digit years, or `TRUE` for every season. Required for
  `"batting"`, `"pitching"`, `"fielding"`, `"team_stats"` and `"plays"`.
  For the other tables `NULL` (the default) keeps every row.

- ...:

  These dots are for future extensions and must be empty.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble with the rows of the table, or `NULL`,
invisibly, when the rows were written to `dbConnection`. If a file
cannot be read, a warning gives the reason and its rows are missing.

## Details

### Tables

These come one file a season, so `seasons` is required:

|  |  |
|----|----|
| table | one row per |
| `batting` | player, team and game, 1871 to 1875 and 1895 on. |
| `pitching` | pitcher, team and game, for the same seasons. |
| `fielding` | player, team, game and position, for the same seasons. |
| `team_stats` | team and game, with the line score and starting lineup, for the same seasons. |
| `plays` | play, 1900, 1903 and 1905 on. About 200,000 rows for a recent season. |

These are one file each. `seasons` filters the ones marked with a season
column, and is an error for the others:

|  |  |  |
|----|----|----|
| table | season column | one row per |
| `game_logs` | `season` | game, 1871 on, with team totals, lineups and umpires. |
| `games` | `season` | game, 1871 to 1875 and 1895 on, with weather and game conditions. |
| `schedules` | `season` | scheduled game, 1877 on, postponed games included. |
| `subsets` | `season` | game in a named set, such as `nohitters` or `postseason`. |
| `players` | `season` | player, team and season, with games at each position. |
| `rosters` | `season` | player on a team's roster, 1871 on. |
| `coaches` | `year` | coach, team and season, 1900 on. |
| `discrepancies` | `year` | difference between Retrosheet's totals and the official ones. |
| `managers` |  | manager. |
| `umpires` |  | umpire. |
| `people` |  | person: names, birth, death, size, hands and career dates. |
| `relatives` |  | pair of related people. |
| `teams` |  | team, with its first and last season. |
| `ballparks` |  | ballpark. |
| `transactions` |  | player in a trade, sale, signing or release, up to February 2022. |
| `ejections` |  | ejection. |

### Working with the tables

- `game_logs` is the only table with results from 1876 to 1894. Its
  `kind` column separates the regular season from All-Star and
  postseason games.

- `batting`, `pitching`, `fielding` and `team_stats` can hold a second
  account of the same game. Keep `stattype == "value"` before adding
  anything up.

- `NA` in a statistic means it is unknown, not zero.

- Every season of `plays` is more than most computers can hold at once.
  Give `dbConnection` and `tablename` to write them to a database a
  season at a time.

- A player on an All-Star roster (`ALS`, `NLS`) is also on their own
  team's in `rosters`.

- Person ids are Retrosheet's.
  [`chadwick_player_lu()`](https://billpetti.github.io/baseballr/reference/chadwick_player_lu.md)
  has them as `key_retro` beside MLB's, and `people` of
  [`load_lahman()`](https://billpetti.github.io/baseballr/reference/load_lahman.md)
  as `retro_id`.

## Examples

``` r
# \donttest{
  try(load_mlb_retrosheet("batting", seasons = 2024))
#> ── Retrosheet data (copyrighted by Retrosheet, www.retrosheet.org) from 
#> ℹ Data updated: 2026-12-25 03:02:26 UTC
#> # A tibble: 72,711 × 40
#>    gid    id    team   b_lp b_seq stattype  b_pa  b_ab   b_r   b_h   b_d
#>    <chr>  <chr> <chr> <int> <int> <chr>    <int> <int> <int> <int> <int>
#>  1 SDN20… bett… LAN       1     1 value        5     4     0     2     0
#>  2 SDN20… ohta… LAN       2     1 value        5     5     0     2     0
#>  3 SDN20… free… LAN       3     1 value        5     2     0     0     0
#>  4 SDN20… smit… LAN       4     1 value        5     4     0     1     0
#>  5 SDN20… munc… LAN       5     1 value        5     3     1     1     0
#>  6 SDN20… hern… LAN       6     1 value        5     5     2     1     0
#>  7 SDN20… outm… LAN       7     1 value        5     3     1     0     0
#>  8 SDN20… heyw… LAN       8     1 value        2     1     0     0     0
#>  9 SDN20… hern… LAN       8     2 value        3     1     0     0     0
#> 10 SDN20… lux-… LAN       9     1 value        5     5     1     0     0
#> # ℹ 72,701 more rows
#> # ℹ 29 more variables: b_t <int>, b_hr <int>, b_rbi <int>, b_sh <int>,
#> #   b_sf <int>, b_hbp <int>, b_w <int>, b_iw <int>, b_k <int>,
#> #   b_sb <int>, b_cs <int>, b_gdp <int>, b_xi <int>, b_roe <int>,
#> #   dh <int>, ph <int>, pr <int>, date <date>, number <int>,
#> #   site <chr>, vishome <chr>, opp <chr>, win <int>, loss <int>,
#> #   tie <int>, gametype <chr>, box <chr>, pbp <chr>, season <int>
  try(load_mlb_retrosheet("ejections"))
#> ── Retrosheet data (copyrighted by Retrosheet, www.retrosheet.org) from 
#> ℹ Data updated: 2026-12-25 03:02:27 UTC
#> # A tibble: 19,931 × 11
#>    gameid       date          dh ejectee  ejecteename team  job   umpire
#>    <chr>        <date>     <int> <chr>    <chr>       <chr> <chr> <chr> 
#>  1 CL6188905250 1889-05-25    NA orr-d101 Dave Orr    CL6   P     goldf…
#>  2 BL2188905280 1889-05-28    NA tuckt103 Tommy Tuck… BL2   P     gaffj…
#>  3 WS8188906010 1889-06-01    NA ewinb101 Buck Ewing  NY1   P     currw…
#>  4 WS8188907300 1889-07-30    NA ewinb101 Buck Ewing  NY1   P     bakep…
#>  5 LS2188908100 1889-08-10    NA raymh101 Harry Raym… LS2   P     goldf…
#>  6 BSN188909142 1889-09-14     2 faatj101 Jay Faatz   CL4   P     currw…
#>  7 BR3188909151 1889-09-15     1 shand101 Dan Shannon LS2   M     goldf…
#>  8 IN3188909190 1889-09-19    NA hanln101 Ned Hanlon  PIT   M     mcquj…
#>  9 BR3188909230 1889-09-23    NA burno101 Oyster Bur… BR3   P     henge…
#> 10 BR3188909230 1889-09-23    NA baldm101 Mark Baldw… CL6   P     henge…
#> # ℹ 19,921 more rows
#> # ℹ 3 more variables: umpirename <chr>, inning <int>, reason <chr>
# }
```
