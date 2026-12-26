# **Load a table of the Lahman Baseball Database**

One table of the Lahman Baseball Database, 2025 edition: season batting,
pitching and fielding for every major league player from 1871 to 2025,
with teams, managers, ballparks, awards, Hall of Fame voting and
postseason totals. The Negro Leagues are included. It reads the
[`mlb_lahman`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/mlb_lahman)
release of sportsdataverse-data, one file per table with every season in
it. sportsdataverse-py's `load_mlb_lahman_*()` functions read the same
files. Needs the arrow package.

## Usage

``` r
load_lahman(table, ..., dbConnection = NULL, tablename = NULL)
```

## Arguments

- table:

  Name of the table, one of those listed under *Tables* below, e.g.
  `"batting"`.

- ...:

  These dots are for future extensions and must be empty.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble with every row of the table, or `NULL`,
invisibly, when the rows were written to `dbConnection`. If the file
cannot be read, a warning gives the reason and the tibble is empty.

## Details

### Tables

|  |  |
|----|----|
| table | one row per |
| `people` | person: names, birth, death, size, hands, career dates and ids. |
| `teams` | team and season: standings, team totals, attendance and park factors. |
| `teams_franchises` | franchise. |
| `teams_half` | team and half of a split season, 1892 to 1981. |
| `parks` | ballpark. |
| `home_games` | team, season and ballpark: home games played there. No Negro Leagues. |
| `batting` | player, season and stint with a team. |
| `pitching` | pitcher, season and stint with a team. |
| `fielding` | player, season, stint and position; the outfield is one position, `OF`. |
| `fielding_of` | player, season and stint: games at each outfield position, 1871 to 1955. |
| `fielding_of_split` | player, season, stint and outfield position, where it is known. |
| `appearances` | player, season and team: games at each position. |
| `managers` | manager, team and season, in order of service. |
| `managers_half` | manager, team and half of a split season, 1892 to 1981. |
| `batting_post` | player, team and postseason round, 1884 on. |
| `pitching_post` | pitcher, team and postseason round, 1884 on. |
| `fielding_post` | player, team, postseason round and position, 1903 on. |
| `series_post` | postseason series, 1884 on. |
| `all_star` | player and All-Star game, 1933 on, Negro League games included. |
| `awards_players` | award won by a player. |
| `awards_managers` | award won by a manager. |
| `awards_share_players` | candidate in the voting for a player award. |
| `awards_share_managers` | candidate in the voting for a manager award. |
| `hall_of_fame` | candidate and Hall of Fame ballot, 1936 on. |
| `college_playing` | player, college and season. The source stopped in 2014. |
| `schools` | college. |
| `salaries` | player, team and season, 1985 to 2016, where the source stopped. |

### Working with the tables

- Column names are snake_case versions of Lahman's: `playerID` is
  `player_id`, `yearID` is `year_id`, `2B` and `3B` are `doubles` and
  `triples`.

- `player_id` joins the tables to each other. For MLB player ids, join
  `retro_id` in `people` to `key_retro` in
  [`chadwick_player_lu()`](https://billpetti.github.io/baseballr/reference/chadwick_player_lu.md).

- A player traded in the middle of a season has one row per stint, so
  sum the stints for season totals.

- `lg_id` is the text `"NA"` for the National Association (1871 to
  1875). That is a league, not a missing value.

- `NA` in a statistic means it is unknown or was not kept that season.

### License

The Lahman Baseball Database is copyright 1996-2025 by SABR, via
generous donation from Sean Lahman, and licensed under a [Creative
Commons Attribution-ShareAlike 3.0 Unported
License](https://creativecommons.org/licenses/by-sa/3.0/). Source:
<https://sabr.org/lahman-database/>. Credit SABR when you use it, and
share anything you adapt from the data under the same license. The
package's own license does not cover this data.

## Examples

``` r
# \donttest{
  try(load_lahman("batting"))
#> ── Lahman Baseball Database (SABR, CC BY-SA 3.0) from the SportsDatavers
#> ℹ Data updated: 2026-12-26 09:52:27 UTC
#> # A tibble: 128,598 × 22
#>    player_id year_id stint team_id lg_id     g    ab     r     h doubles
#>    <chr>       <int> <int> <chr>   <chr> <int> <int> <int> <int>   <int>
#>  1 aardsda01    2004     1 SFN     NL       11     0     0     0       0
#>  2 aardsda01    2006     1 CHN     NL       45     2     0     0       0
#>  3 aardsda01    2007     1 CHA     AL       25     0     0     0       0
#>  4 aardsda01    2008     1 BOS     AL       47     1     0     0       0
#>  5 aardsda01    2009     1 SEA     AL       73     0     0     0       0
#>  6 aardsda01    2010     1 SEA     AL       53     0     0     0       0
#>  7 aardsda01    2012     1 NYA     AL        1     0     0     0       0
#>  8 aardsda01    2013     1 NYN     NL       43     0     0     0       0
#>  9 aardsda01    2015     1 ATL     NL       33     1     0     0       0
#> 10 aaronha01    1954     1 ML1     NL      122   468    58   131      27
#> # ℹ 128,588 more rows
#> # ℹ 12 more variables: triples <int>, hr <int>, rbi <int>, sb <int>,
#> #   cs <int>, bb <int>, so <int>, ibb <int>, hbp <int>, sh <int>,
#> #   sf <int>, gidp <int>
# }
```
