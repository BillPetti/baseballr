
# **baseballr** <a href='https://billpetti.github.io/baseballr/'><img alt="baseballr hex logo" src='https://raw.githubusercontent.com/billpetti/baseballr/master/logo.png' align="right" width="30%" min-width="100px" /></a>

<!-- badges: start -->

[![CRAN version](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=CRAN%20version&prefix=v&query=%24.Version&url=https%3A%2F%2Fcrandb.r-pkg.org%2Fbaseballr)](https://CRAN.R-project.org/package=baseballr)
[![CRAN downloads](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=Downloads&query=%24%5B0%5D.downloads&url=https%3A%2F%2Fcranlogs.r-pkg.org%2Fdownloads%2Ftotal%2F2021-10-26%3Alast-day%2Fbaseballr)](https://CRAN.R-project.org/package=baseballr)
[![R-universe](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=r-universe&prefix=v&query=%24.Version&url=https%3A%2F%2Fsportsdataverse.r-universe.dev%2Fapi%2Fpackages%2Fbaseballr)](https://sportsdataverse.r-universe.dev/baseballr)
[![Version-Number](https://img.shields.io/github/r-package/v/BillPetti/baseballr?label=baseballr&logo=R&style=for-the-badge)](https://github.com/BillPetti/baseballr/)
[![R-CMD-check](https://img.shields.io/github/actions/workflow/status/BillPetti/baseballr/R-CMD-check.yaml?branch=master&label=R-CMD-Check&logo=R&logoColor=white&style=for-the-badge)](https://github.com/BillPetti/baseballr/actions/workflows/R-CMD-check.yaml)
[![Coverage](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2FBillPetti%2Fbaseballr%2Fbadges%2Fcoverage.json&logo=codecov&style=for-the-badge)](https://github.com/BillPetti/baseballr/actions/workflows/test-coverage.yaml)
[![pkgdown](https://img.shields.io/github/actions/workflow/status/BillPetti/baseballr/pkgdown.yaml?branch=master&label=pkgdown&logo=github&style=for-the-badge)](https://github.com/BillPetti/baseballr/actions/workflows/pkgdown.yaml)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg?style=for-the-badge&logo=github)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg?style=for-the-badge)](https://github.com/BillPetti/baseballr/blob/master/LICENSE.md)
[![Contributors](https://img.shields.io/github/contributors/BillPetti/baseballr?style=for-the-badge)](https://github.com/BillPetti/baseballr/graphs/contributors)
[![GitHub stars](https://img.shields.io/github/stars/BillPetti/baseballr?style=for-the-badge&logo=github)](https://github.com/BillPetti/baseballr)
[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)
<!-- badges: end -->

`baseballr` is a package written for R focused on baseball analysis. It
includes functions for acquiring data from a range of sources — the [MLB
Stats API](https://statsapi.mlb.com/), [ESPN](https://www.espn.com/)
(MLB and NCAA college baseball), [Fox
Sports](https://www.foxsports.com/),
[FanGraphs.com](https://www.fangraphs.com/),
[Baseball-Reference.com](https://www.baseball-reference.com/),
[baseballsavant.mlb.com](https://baseballsavant.mlb.com/), the [NCAA
stats site](https://stats.ncaa.org/), Spotrac, the Chadwick Bureau
register, and Retrosheet. It also includes functions for calculating
metrics, such as wOBA, FIP, and team-level consistency over custom time
frames.

You can read more about some of the functions and how to use them at its
[official site](https://billpetti.github.io/baseballr/) as well as this
[Hardball Times
article](https://tht.fangraphs.com/developing-the-baseballr-package-for-r/).

## **Data status**

The `load_*()` functions read release assets on
[sportsdataverse-data](https://github.com/sportsdataverse/sportsdataverse-data/releases).
The badges below are rebuilt nightly from each producer’s latest
workflow run and newest release files; idle means the sport is out of
season. Full detail:
[sportsdataverse.org/status](https://sportsdataverse.org/status).

| Dataset                                                                                              | Data updated                                                                                                                                                                                                                                                                 | Through                                                                                                                                                                                                                                                                        | Pipeline                                                                                                                                                                                                                                                           | Update workflows                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| :--------------------------------------------------------------------------------------------------- | :--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | :----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | :----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | :---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| [MLB and college baseball](https://github.com/sportsdataverse/baseballr-data)                        | [![baseballr-data data updated](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fbaseballr-data%2Fupdated.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases)         | [![baseballr-data through season](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fbaseballr-data%2Fthrough.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases)         | [![baseballr-data pipeline state](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fbaseballr-data%2Fstatus.json)](https://sportsdataverse.org/status#baseballr-data)             | [![baseballr-data mlb\_models\_cron](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fbaseballr-data%2Fwf-mlb_models_cron.json)](https://github.com/sportsdataverse/baseballr-data/actions/workflows/mlb_models_cron.yml) [![baseballr-data daily\_ncaa\_baseball](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fbaseballr-data%2Fwf-daily_ncaa_baseball.json)](https://github.com/sportsdataverse/baseballr-data/actions/workflows/daily_ncaa_baseball.yml) |
| [Conference, division and ballpark reference](https://github.com/sportsdataverse/sdv-reference-data) | [![sdv-reference-data data updated](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fsdv-reference-data%2Fupdated.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![sdv-reference-data through season](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fsdv-reference-data%2Fthrough.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![sdv-reference-data pipeline state](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fsdv-reference-data%2Fstatus.json)](https://sportsdataverse.org/status#sdv-reference-data) | —                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   |

## **Installation**

You can install the CRAN version of [**`baseballr`**](https://CRAN.R-project.org/package=baseballr) with:

```r
install.packages("baseballr")
```

You can install the latest build from [R-universe](https://sportsdataverse.r-universe.dev/baseballr) with:

```r
install.packages("baseballr", repos = c("https://sportsdataverse.r-universe.dev", getOption("repos")))
```

You can install the development version of [**`baseballr`**](https://github.com/BillPetti/baseballr/) from GitHub with:

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("BillPetti/baseballr")
# or, with remotes:
# if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
# remotes::install_github("BillPetti/baseballr")
```

## **Quick start**

```r
library(baseballr)

# MLB schedule for a season (level_ids = 1 is the majors)
mlb_schedule(season = 2024, level_ids = "1")

# Statcast pitch-level data for a short date range
statcast_search(start_date = "2024-04-01", end_date = "2024-04-02", player_type = "pitcher")

# Look up a player's ids across MLBAM, FanGraphs, Baseball-Reference and Retrosheet
playerid_lookup(last_name = "Ohtani", first_name = "Shohei")

# Pre-computed Stuff+ from the SportsDataverse data releases
load_mlb_stuff_plus(seasons = 2024)
```

More worked examples are in **Functionality** below and in the [Getting Started](https://billpetti.github.io/baseballr/articles/baseballr.html) vignette.

## **Functionality**

The package consists of two main sets of functions: data acquisition and
metric calculation.

Data acquisition spans the MLB Stats API (`mlb_*()`, including
situational splits via `sit_codes`), Baseball Savant / Statcast
(`statcast_search()` for MLB plus `statcast_search_minors()` and
`statcast_search_wbc()` for the minor-league and World Baseball Classic
routes), FanGraphs (`fg_*()`), Baseball Reference (`bref_*()`), ESPN
(`espn_mlb_*()`, `espn_college_baseball_*()`), Fox Sports
(`fox_mlb_*()`), NCAA (`ncaa_*()`), Spotrac (`sptrc_*()`), the Chadwick
Bureau register (`chadwick_*()`), and Retrosheet (`retrosheet_data()`).
Pre-computed season datasets — NCAA schedules/pbp, umpire ids, and
eleven MLB model datasets (expected stats, Stuff+, OAA, catcher framing,
run/win expectancy, and more) — load from the SportsDataverse data
releases via the `load_*()` family. The same family loads
season-by-season league, division and conference memberships
(`load_mlb_groups()`, `load_mlb_group_seasons()`,
`load_mlb_group_aliases()`, `load_mlb_team_group_seasons()` and their
`load_ncaa_baseball_*()` twins), MLB park dimensions by season
(`load_mlb_park_dimensions()`), the outfield wall outlines of 21 parks
(`load_mlb_park_outlines()`), any table of the Lahman Baseball Database,
1871 to 2025 (`load_lahman()`; data copyright SABR, CC BY-SA 3.0), 36
Baseball Savant leaderboards (`load_mlb_savant_leaderboard()`), team ids
by season since 1871 (`load_mlb_team_ids()`), and Retrosheet’s games,
box scores and play-by-play (`load_mlb_retrosheet()`). The Retrosheet
information was obtained free of charge from and is copyrighted by
Retrosheet. Interested parties may contact Retrosheet at
“www.retrosheet.org”.

For example, if you want to see the standings for a specific MLB
division on a given date, you can use the `bref_standings_on_date()`
function. Just pass the year, month, day, and division you want:

``` r
library(baseballr)
library(dplyr)
bref_standings_on_date("2015-08-01", "NL East", from = FALSE)
```

    ## ── MLB Standings on Date data from baseball-reference.com ─── baseballr 2.0.0 ──

    ## ℹ Data updated: 2026-08-26 15:15:59 EDT

    ## # A tibble: 5 × 8
    ##   Tm        W     L `W-L%` GB       RS    RA `pythW-L%`
    ##   <chr> <int> <int>  <dbl> <chr> <int> <int>      <dbl>
    ## 1 WSN      54    48  0.529 --      422   391      0.535
    ## 2 NYM      54    50  0.519 1.0     368   373      0.494
    ## 3 ATL      46    58  0.442 9.0     379   449      0.423
    ## 4 MIA      42    62  0.404 13.0    370   408      0.455
    ## 5 PHI      41    64  0.39  14.5    386   511      0.374

Right now the function works as far as back as 1994, which is when both
leagues split into three divisions.

You can also pull data for all hitters over a specific date range. Here
are the results for all hitters from August 1st through October 3rd
during the 2015 season:

``` r
data <- bref_daily_batter("2015-08-01", "2015-10-03") 
data %>%
  dplyr::glimpse()
```

    ## Rows: 764
    ## Columns: 30
    ## $ bbref_id <chr> "machama01", "duffyma01", "altuvjo01", "eatonad02", "choosh01…
    ## $ season   <int> 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2…
    ## $ Name     <chr> "Manny Machado", "Matt Duffy", "Jose Altuve", "Adam Eaton", "…
    ## $ Age      <dbl> 22, 24, 25, 26, 32, 21, 27, 28, 36, 28, 29, 29, 27, 29, 27, 2…
    ## $ Level    <chr> "Maj-AL", "Maj-NL", "Maj-AL", "Maj-AL", "Maj-AL", "Maj-AL", "…
    ## $ Team     <chr> "Baltimore", "San Francisco", "Houston", "Chicago", "Texas", …
    ## $ G        <dbl> 59, 59, 57, 58, 58, 58, 59, 58, 59, 57, 55, 57, 57, 58, 56, 5…
    ## $ PA       <dbl> 266, 264, 262, 262, 260, 259, 259, 258, 257, 257, 255, 255, 2…
    ## $ AB       <dbl> 237, 248, 244, 230, 211, 224, 239, 235, 231, 233, 213, 218, 2…
    ## $ R        <dbl> 36, 33, 30, 37, 48, 35, 32, 29, 37, 27, 50, 37, 36, 25, 38, 4…
    ## $ H        <dbl> 66, 71, 81, 74, 71, 79, 54, 66, 75, 48, 65, 56, 61, 51, 78, 5…
    ## $ X1B      <dbl> 43, 54, 53, 56, 47, 51, 34, 37, 48, 30, 34, 32, 35, 33, 66, 2…
    ## $ X2B      <dbl> 10, 12, 19, 12, 14, 17, 6, 17, 16, 11, 13, 13, 15, 10, 7, 13,…
    ## $ X3B      <dbl> 0, 2, 3, 1, 1, 4, 1, 0, 2, 1, 2, 4, 0, 1, 3, 0, 4, 0, 1, 1, 0…
    ## $ HR       <dbl> 13, 3, 6, 5, 9, 7, 13, 12, 9, 6, 16, 7, 11, 7, 2, 20, 9, 8, 8…
    ## $ RBI      <dbl> 32, 30, 18, 31, 34, 32, 27, 40, 53, 21, 50, 19, 31, 39, 23, 4…
    ## $ BB       <dbl> 26, 15, 10, 23, 39, 18, 16, 17, 21, 21, 34, 33, 21, 39, 12, 3…
    ## $ IBB      <dbl> 1, 0, 1, 1, 1, 0, 0, 6, 1, 1, 0, 1, 1, 5, 0, 4, 3, 3, 7, 2, 2…
    ## $ uBB      <dbl> 25, 15, 9, 22, 38, 18, 16, 11, 20, 20, 34, 32, 20, 34, 12, 35…
    ## $ SO       <dbl> 42, 35, 28, 55, 51, 38, 68, 56, 29, 53, 46, 62, 41, 48, 27, 7…
    ## $ HBP      <dbl> 2, 0, 4, 5, 8, 1, 3, 5, 1, 1, 2, 3, 3, 1, 1, 6, 1, 3, 4, 1, 0…
    ## $ SH       <dbl> 0, 0, 1, 2, 1, 11, 0, 0, 0, 0, 1, 0, 0, 0, 2, 0, 0, 0, 0, 0, …
    ## $ SF       <dbl> 1, 1, 3, 2, 1, 5, 1, 1, 4, 2, 5, 1, 2, 2, 3, 0, 3, 2, 3, 4, 3…
    ## $ GDP      <dbl> 5, 9, 6, 1, 1, 4, 2, 2, 9, 7, 5, 1, 4, 8, 1, 2, 3, 10, 5, 4, …
    ## $ SB       <dbl> 6, 8, 11, 9, 2, 10, 0, 0, 0, 3, 3, 4, 5, 4, 24, 2, 1, 0, 6, 0…
    ## $ CS       <dbl> 4, 0, 4, 4, 0, 2, 0, 0, 0, 1, 0, 1, 3, 2, 7, 2, 3, 0, 2, 0, 0…
    ## $ BA       <dbl> 0.279, 0.286, 0.332, 0.322, 0.337, 0.353, 0.226, 0.281, 0.325…
    ## $ OBP      <dbl> 0.353, 0.326, 0.364, 0.392, 0.456, 0.395, 0.282, 0.341, 0.377…
    ## $ SLG      <dbl> 0.485, 0.387, 0.508, 0.448, 0.540, 0.558, 0.423, 0.506, 0.528…
    ## $ OPS      <dbl> 0.839, 0.713, 0.872, 0.840, 0.996, 0.953, 0.705, 0.848, 0.906…

In terms of metric calculation, the package allows the user to calculate
the consistency of team scoring and run prevention for any year using
`team_consistency()`:

``` r
team_consistency(2015)
```

    ## # A tibble: 30 × 5
    ##    Team  Con_R Con_RA Con_R_Ptile Con_RA_Ptile
    ##    <chr> <dbl>  <dbl>       <dbl>        <dbl>
    ##  1 ARI    0.37   0.36          17           15
    ##  2 ATL    0.41   0.4           88           63
    ##  3 BAL    0.4    0.38          70           42
    ##  4 BOS    0.39   0.4           52           63
    ##  5 CHC    0.38   0.41          30           85
    ##  6 CHW    0.39   0.4           52           63
    ##  7 CIN    0.41   0.36          88           15
    ##  8 CLE    0.41   0.4           88           63
    ##  9 COL    0.35   0.34           7            3
    ## 10 DET    0.39   0.38          52           42
    ## # ℹ 20 more rows

You can also calculate wOBA per plate appearance and wOBA on contact for
any set of data over any date range, provided you have the data
available.

Simply pass the proper data frame to `woba_plus`:

``` r
data %>%
  dplyr::filter(PA > 200) %>%
  woba_plus %>%
  dplyr::arrange(desc(wOBA)) %>%
  dplyr::select(Name, Team, season, PA, wOBA, wOBA_CON) %>%
  dplyr::glimpse()
```

    ## Rows: 117
    ## Columns: 6
    ## $ Name     <chr> "Edwin Encarnación", "Bryce Harper", "David Ortiz", "Joey Vot…
    ## $ Team     <chr> "Toronto", "Washington", "Boston", "Cincinnati", "Baltimore",…
    ## $ season   <int> 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2015, 2…
    ## $ PA       <dbl> 216, 248, 213, 251, 253, 260, 245, 255, 223, 241, 223, 259, 2…
    ## $ wOBA     <dbl> 0.490, 0.450, 0.449, 0.445, 0.434, 0.430, 0.430, 0.422, 0.410…
    ## $ wOBA_CON <dbl> 0.555, 0.529, 0.541, 0.543, 0.617, 0.495, 0.481, 0.494, 0.459…

You can also generate these wOBA-based stats, as well as FIP, for
pitchers using the `fip_plus()` function:

``` r
bref_daily_pitcher("2015-04-05", "2015-04-30") %>% 
  fip_plus() %>% 
  dplyr::select(season, Name, IP, ERA, SO, uBB, HBP, HR, FIP, wOBA_against, wOBA_CON_against) %>%
  dplyr::arrange(dplyr::desc(IP)) %>% 
  head(10)
```

    ## ── MLB Daily Pitcher data from baseball-reference.com ─────── baseballr 2.0.0 ──

    ## ℹ Data updated: 2026-08-26 15:18:54 EDT

    ## # A tibble: 10 × 11
    ##    season Name               IP   ERA    SO   uBB   HBP    HR   FIP wOBA_against
    ##     <int> <chr>           <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>        <dbl>
    ##  1   2015 Johnny Cueto     37    1.95    38     4     2     3  2.62        0.21 
    ##  2   2015 Dallas Keuchel   37    0.73    22    11     0     0  2.84        0.169
    ##  3   2015 Sonny Gray       36.1  1.98    25     6     1     1  2.69        0.218
    ##  4   2015 Mike Leake       35.2  3.03    25     7     0     5  4.16        0.24 
    ##  5   2015 Félix Hernández  34.2  1.82    36     6     3     1  2.2         0.225
    ##  6   2015 Corey Kluber     34    4.24    36     5     2     2  2.4         0.295
    ##  7   2015 Jake Odorizzi    33.2  2.41    26     8     1     0  2.38        0.213
    ##  8   2015 Josh Collmenter  32.2  2.76    16     3     0     1  2.82        0.29 
    ##  9   2015 Bartolo Colón    32.2  3.31    25     1     0     4  3.29        0.28 
    ## 10   2015 Zack Greinke     32.2  1.93    27     7     1     2  3.01        0.24 
    ## # ℹ 1 more variable: wOBA_CON_against <dbl>

## **Issues**

Please leave any suggestions or bugs in the [Issues
section](https://github.com/billpetti/baseballr/issues).

## **Pull Requests**

Pull request are welcome, but I cannot guarantee that they will be
accepted or accepted quickly. Please branch from `master` and open pull
requests against `master`; see
[CONTRIBUTING.md](https://github.com/BillPetti/baseballr/blob/master/CONTRIBUTING.md).

## **Documentation**

- [Package site](https://billpetti.github.io/baseballr/)
- [Function reference](https://billpetti.github.io/baseballr/reference/index.html)
- Vignettes:
  - [Getting Started with baseballr](https://billpetti.github.io/baseballr/articles/baseballr.html)
  - [NCAA Scraping](https://billpetti.github.io/baseballr/articles/ncaa_scraping.html)
  - [Plotting Statcast data](https://billpetti.github.io/baseballr/articles/plotting_statcast.html)
  - [Using Statcast Pitch Data](https://billpetti.github.io/baseballr/articles/using_statcast_pitch_data.html)
- [News and release notes](https://billpetti.github.io/baseballr/news/index.html)

## **Breaking Changes**

[**Full News on
Releases**](https://billpetti.github.io/baseballr/news/index.html)

## **Companion packages**

These packages work directly on `baseballr` data:

* [**`sdvplotR`**](https://sdvplotR.sportsdataverse.org/) — team logos, colors, headshots and `gt` tables for every SportsDataverse league, `league = "mlb"` included (`install.packages("sdvplotR")`).
* [**`sportyR`**](https://sportyR.sportsdataverse.org/) — regulation playing surfaces for `ggplot2`, including the baseball field (`geom_baseball("mlb")`). CRAN: `install.packages("sportyR")`.
* [**`mlbplotR`**](https://camdenk.github.io/mlbplotR/) — MLB logos, colors and headshots for `ggplot2` and `gt`. CRAN: `install.packages("mlbplotR")`.

## **The SportsDataverse**

[**`baseballr`**](https://billpetti.github.io/baseballr/) is part of the [SportsDataverse](https://sportsdataverse.org/), a set of
open-source packages for sports data.

| Package | Sport / Scope |
|---|---|
| [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) | College football |
| [**hoopR**](https://hoopR.sportsdataverse.org/) | Men's basketball (NBA and NCAA) |
| [**wehoop**](https://wehoop.sportsdataverse.org/) | Women's basketball (WNBA and NCAA) |
| [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) | Hockey (NHL and PWHL) |
| [**baseballr**](https://billpetti.github.io/baseballr/) | Baseball (MLB, MiLB, NCAA) |
| [**softballR**](https://github.com/sportsdataverse/softballR) | College softball |
| [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) | Sports betting odds |
| [**recruitR**](https://recruitR.sportsdataverse.org/) | College football recruiting |
| [**usfootballR**](https://usfootballR.sportsdataverse.org/) | US soccer |
| [**cfbseedR**](https://cfbseedR.sportsdataverse.org/) · [**cfb4th**](https://cfb4th.sportsdataverse.org/) | CFB playoff simulation · fourth-down decisions |
| [**cfbplotR**](https://cfbplotR.sportsdataverse.org/) · [**sdvplotR**](https://sdvplotR.sportsdataverse.org/) · [**sportyR**](https://sportyR.sportsdataverse.org/) | Logos, colors, tables · playing surfaces |
| [**sportsdataverse-R**](https://r.sportsdataverse.org/) | Umbrella R metapackage |
| [**sportsdataverse-py**](https://py.sportsdataverse.org/) · [**sportsdataverse.js**](https://js.sportsdataverse.org/) | Python and Node.js |

See the full ecosystem at [sportsdataverse.org](https://sportsdataverse.org/).

## **Follow the [SportsDataverse](https://x.com/SportsDataverse) on X and star this repo**

[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

[![GitHub stars](https://img.shields.io/github/stars/billpetti/baseballr.svg?color=eee&logo=github&style=for-the-badge&label=Star%20baseballr&maxAge=2592000)](https://github.com/BillPetti/baseballr/)

## **Our Authors**

-   [Bill Petti](https://x.com/BillPetti)
<a href="https://x.com/BillPetti" target="blank"><img src="https://img.shields.io/twitter/follow/BillPetti?color=blue&label=%40BillPetti&logo=x&style=for-the-badge" alt="@BillPetti" /></a>
<a href="https://github.com/BillPetti" target="blank"><img src="https://img.shields.io/github/followers/BillPetti?color=eee&logo=Github&style=for-the-badge" alt="@BillPetti" /></a>

-   [Saiem Gilani](https://x.com/saiemgilani)
<a href="https://x.com/saiemgilani" target="blank"><img src="https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge" alt="@saiemgilani" /></a>
<a href="https://github.com/saiemgilani" target="blank"><img src="https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge" alt="@saiemgilani" /></a>

## **Our Contributors (they're awesome)**

  - Ben Baumer (@BaumerBen)  
    <!-- <a href="https://x.com/BaumerBen" target="blank"><img src="https://img.shields.io/twitter/follow/BaumerBen?color=blue&label=%40BaumerBen&logo=x&style=for-the-badge" alt="@BaumerBen" /></a> -->
    <a href="https://github.com/beanumber" target="blank"><img src="https://img.shields.io/github/followers/beanumber?color=eee&logo=Github&style=for-the-badge" alt="@beanumber" /></a>

  - Ben Dilday (@BenDilday)  
    <!-- <a href="https://x.com/BenDilday" target="blank"><img src="https://img.shields.io/twitter/follow/BenDilday?color=blue&label=%40BenDilday&logo=x&style=for-the-badge" alt="@BenDilday" /></a>  -->
    <a href="https://github.com/bdilday" target="blank"><img src="https://img.shields.io/github/followers/bdilday?color=eee&logo=Github&style=for-the-badge" alt="@bdilday" /></a>

  - Robert Frey (@RobertFrey40)  
    <!-- <a href="https://x.com/RobertFrey40" target="blank"><img src="https://img.shields.io/twitter/follow/RobertFrey40?color=blue&label=%40RobertFrey40&logo=x&style=for-the-badge" alt="@RobertFrey40" /></a>  -->
    <a href="https://github.com/robert-frey" target="blank"><img src="https://img.shields.io/github/followers/robert-frey?color=eee&logo=Github&style=for-the-badge" alt="@robert-frey" /></a>

  - Camden Kay (@k\_camden)  
    <!-- <a href="https://x.com/k_camden" target="blank"><img src="https://img.shields.io/twitter/follow/k_camden?color=blue&label=%40k_camden&logo=x&style=for-the-badge" alt="@k_camden" /></a>  -->
    <a href="https://github.com/camdenk" target="blank"><img src="https://img.shields.io/github/followers/camdenk?color=eee&logo=Github&style=for-the-badge" alt="@camdenk" /></a>

<!-- cheatsheet-section -->
## **Cheat sheet**

A printable one-page reference for **`baseballr`** — the function families, the loaders, and what each one returns.

📄 **[Download the baseballr cheat sheet (PDF)](https://sportsdataverse.org/cheatsheets/baseballr.pdf)**

Free to download, print and hand out; light and dark, US Letter landscape.
Every SportsDataverse package has one — browse them all at
**[sportsdataverse.org/cheatsheets](https://sportsdataverse.org/cheatsheets)**.

## **Code of Conduct**

Please note that the baseballr project is released with a [Contributor Code of Conduct](https://billpetti.github.io/baseballr/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.

## **Citations**

To cite the [**`baseballr`**](https://billpetti.github.io/baseballr/) R
package in publications, use:

BibTeX Citation

``` bibtex
@misc{petti_gilani_baseballr,
  author = {Bill Petti and Saiem Gilani},
  title = {baseballr: The SportsDataverse's R Package for Baseball Data.},
  url = {https://billpetti.github.io/baseballr/},
  doi = {10.32614/CRAN.package.baseballr},
  year = {2026}
}
```

## **License**

[MIT](https://github.com/BillPetti/baseballr/blob/master/LICENSE.md) © baseballr Authors. See [LICENSE.md](https://github.com/BillPetti/baseballr/blob/master/LICENSE.md).
