# **Load MLB pitches (one row per pitch) from the SportsDataverse data repo**

One row per pitch of every MLB game in a season, from the MLB Stats API
game feed, published per season to the `mlb_pitches` release tag on the
[sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
`game_pk` and `at_bat_index` join it to
[`load_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/load_mlb_pbp.md).

## Usage

``` r
load_mlb_pitches(
  seasons = most_recent_mlb_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit seasons, or `TRUE` for every published season.
  (Min: 1988)

- ...:

  Must be empty: a misspelled or positional argument is an error rather
  than silently ignored.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble:

|  |  |  |
|----|----|----|
| col_name | types | description |
| game_pk | integer | statsapi game identifier; the join key to every other MLB release. |
| at_bat_index | integer | Zero-based index of the plate appearance within the game; joins to mlb_pbp and mlb_runners. |
| pitch_number | integer | One-based pitch number within the plate appearance. |
| batter_id | integer | statsapi person id of the batter. |
| pitcher_id | integer | statsapi person id of the pitcher. |
| pitch_type | character | Classified pitch-type code (FF, SL, CH, ...). statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
| pitch_name | character | Human-readable pitch type. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
| call_code | character | Umpire call code (B, C, S, X, ...). |
| call_description | character | Human-readable umpire call. |
| balls | integer | Ball count BEFORE the pitch. |
| strikes | integer | Strike count BEFORE the pitch. |
| outs | integer | Outs BEFORE the pitch. |
| start_speed | numeric | Release speed in mph. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
| end_speed | numeric | Speed crossing the plate in mph. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
| spin_rate | numeric | Spin rate in rpm. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
| extension | numeric | Release extension toward the plate in feet. Later than the rest of `pitchData`: measured 0% through 2016 and ~100% from 2017, so it is null for the 2007-2016 PITCHf/x seasons that do carry speed and spin. |
| px | numeric | Horizontal location crossing the plate in feet from the plate's centre, catcher's view. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
| pz | numeric | Height crossing the plate in feet above the ground. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
| sz_top | numeric | Top of the batter's strike zone in feet. Derived from the batter, not `pitchData`, so it is populated back to 1988. |
| sz_bot | numeric | Bottom of the batter's strike zone in feet. Derived from the batter, not `pitchData`, so it is populated back to 1988. |
| launch_speed | numeric | Exit velocity off the bat in mph. statsapi `hitData`, Statcast-era and batted balls only: null before 2015 and ~17% populated after, which is the share of pitches put in play rather than a coverage gap. |
| launch_angle | numeric | Vertical launch angle in degrees. statsapi `hitData`, Statcast-era and batted balls only: null before 2015 and ~17% populated after, which is the share of pitches put in play rather than a coverage gap. |
| total_distance | numeric | Batted-ball distance travelled in feet. statsapi `hitData`, Statcast-era and batted balls only: null before 2015 and ~17% populated after, which is the share of pitches put in play rather than a coverage gap. |
| trajectory | character | Batted-ball trajectory (`ground_ball`, `line_drive`, `fly_ball`, `popup`). Legacy scorer field, batted balls only: ~20% populated in every season back to 1988, and present long before Statcast. |
| hardness | character | Scorer's contact-quality grade (`soft`, `medium`, `hard`). Legacy scorer field, batted balls only: ~20% populated in every season back to 1988, and present long before Statcast. |
| abs_challenge_team_id | integer | MLB team id of the team that challenged this pitch's ball or strike call (MLB's Automated Ball-Strike, or ABS, challenge system). `NA` when the feed records no challenge. Regular-season and postseason games have challenges from 2026. |
| abs_challenge_player_id | integer | MLB player id of the batter, pitcher or catcher who challenged the call; `NA` when the feed records no challenge. |
| abs_challenge_overturned | logical | `TRUE` when the challenge changed the call, `FALSE` when the call stood, `NA` when the feed records no challenge. `call_code` is the call after the challenge. |
| is_placeholder | logical | `TRUE` for each pitch of a plate appearance whose pitches look made up in MLB's own feed (1988 to 1999 only): one for a ball in play, three swinging strikes for a strikeout, four balls for a walk, in a long run of such plate appearances or through a 1999 game's extra innings. Intentional walks and hit batters among them are marked too. This is a SportsDataverse rule, not an MLB field; `FALSE` means the rule did not find it. Leave these rows out of pitch counts. |

## Examples

``` r
# \donttest{
  try(load_mlb_pitches(2020))
#> ── MLB pitches from the SportsDataverse data repo ─── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-30 06:57:57 UTC
#> # A tibble: 279,660 × 29
#>    game_pk at_bat_index pitch_number batter_id pitcher_id pitch_type
#>      <int>        <int>        <int>     <int>      <int> <chr>     
#>  1  630099            0            1    641658     592662 FF        
#>  2  630099            0            2    641658     592662 FF        
#>  3  630099            0            3    641658     592662 SL        
#>  4  630099            0            4    641658     592662 SL        
#>  5  630099            0            5    641658     592662 FF        
#>  6  630099            0            6    641658     592662 FF        
#>  7  630099            0            7    641658     592662 FF        
#>  8  630099            1            1    596115     592662 KC        
#>  9  630099            1            2    596115     592662 SL        
#> 10  630099            1            3    596115     592662 KC        
#> # ℹ 279,650 more rows
#> # ℹ 23 more variables: pitch_name <chr>, call_code <chr>,
#> #   call_description <chr>, balls <int>, strikes <int>, outs <int>,
#> #   start_speed <dbl>, end_speed <dbl>, spin_rate <dbl>,
#> #   extension <dbl>, px <dbl>, pz <dbl>, sz_top <dbl>, sz_bot <dbl>,
#> #   launch_speed <dbl>, launch_angle <dbl>, total_distance <dbl>,
#> #   trajectory <chr>, hardness <chr>, abs_challenge_team_id <int>, …
# }
```
