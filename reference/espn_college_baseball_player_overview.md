# **Get ESPN College Baseball Athlete Overview**

**Get ESPN College Baseball Athlete Overview**

**Get ESPN College Baseball Athlete Overview**

## Usage

``` r
espn_college_baseball_player_overview(
  athlete_id,
  season = most_recent_college_baseball_season(),
  ...
)
```

## Arguments

- athlete_id:

  ESPN athlete identifier (character or numeric).

- season:

  Season year (numeric). Defaults to the most recent college baseball
  season.

- ...:

  Additional arguments; currently unused.

## Value

A named list of data frames: `Statistics`, `NextGame`, `Last5Games`,
`Headlines`, `FantasyOutlook`. A part ESPN sends nothing for (all of
them, for many college players) is an empty data frame.

**Statistics**, one row per split (the season and the career)

|  |  |  |
|----|----|----|
| col_name | types | description |
| split_name | character | Name of the split, such as 'Regular Season' or 'Career'. |

plus one numeric column per statistic ESPN lists for the player, such as
`at_bats`, `hits`, `home_runs`, `rbi` and `ops` for a hitter, or
`innings`, `strikeouts` and `era` for a pitcher. `innings` keeps
baseball's notation: `6.2` is six innings and two outs.

**NextGame**, the last game played when the season is over

|  |  |  |
|----|----|----|
| col_name | types | description |
| id | character | ESPN event identifier of the game. |
| date | character | Start of the game (ISO 8601, UTC). |
| name | character | Name of the game, such as 'Tampa Bay Rays at New York Yankees'. |
| short_name | character | Short name of the game, such as 'TB @ NYY'. |

**Last5Games**, newest first

|  |  |  |
|----|----|----|
| col_name | types | description |
| id | character | ESPN event identifier of the game. |
| at_vs | character | 'vs' for a home game, '@' for a road game. |
| game_date | character | Start of the game (ISO 8601, UTC). |
| score | character | Final score, the winner's runs first. |
| home_team_id | character | ESPN identifier of the home team. |
| away_team_id | character | ESPN identifier of the away team. |
| home_team_score | character | Runs scored by the home team. |
| away_team_score | character | Runs scored by the away team. |
| game_result | character | Result for the player's team ('W' or 'L'). |
| league_name | character | Name of the league. |
| league_abbreviation | character | Abbreviation of the league. |
| league_short_name | character | Short name of the league. |
| team_id | character | ESPN identifier of the player's team. |
| team_uid | character | ESPN universal identifier (UID) of the player's team. |
| team_abbreviation | character | Abbreviation of the player's team (e.g. 'NYY'). |
| team_logo | character | Logo URL of the player's team. |
| team_is_all_star | character | Whether the player's team is an All-Star team. |
| opponent_id | character | ESPN identifier of the opponent. |
| opponent_uid | character | ESPN universal identifier (UID) of the opponent. |
| opponent_display_name | character | Name of the opponent. |
| opponent_abbreviation | character | Abbreviation of the opponent. |
| opponent_logo | character | Logo URL of the opponent. |
| opponent_logo_dark | character | Logo URL of the opponent, for dark backgrounds. |
| event_id | character | ESPN event identifier of the game, the same as `id`. |

plus the player's statistics in the game, one numeric column each.

**Headlines**

|             |           |                                                     |
|-------------|-----------|-----------------------------------------------------|
| col_name    | types     | description                                         |
| headline    | character | News headline.                                      |
| description | character | Summary of the article.                             |
| published   | character | Publication timestamp (ISO 8601).                   |
| byline      | character | Author of the article.                              |
| type        | character | Kind of article, such as 'HeadlineNews' or 'Media'. |

**FantasyOutlook**, the latest RotoWire note on the player

|  |  |  |
|----|----|----|
| col_name | types | description |
| outlook | character | Text of the note. |
| headline | character | The news the note is about. |
| published | character | Time the note was published, as ESPN writes it (e.g. 'Wed Oct 21 08:25:32 PDT 2026'). |

## See also

Other ESPN College Baseball Functions:
[`espn_college_baseball_athletes_index()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_athletes_index.md),
[`espn_college_baseball_calendar()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_calendar.md),
[`espn_college_baseball_coach()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_coach.md),
[`espn_college_baseball_coach_record()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_coach_record.md),
[`espn_college_baseball_coach_season()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_coach_season.md),
[`espn_college_baseball_coaches()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_coaches.md),
[`espn_college_baseball_conferences()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_conferences.md),
[`espn_college_baseball_game_all()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_all.md),
[`espn_college_baseball_game_broadcasts()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_broadcasts.md),
[`espn_college_baseball_game_official_detail()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_official_detail.md),
[`espn_college_baseball_game_officials()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_officials.md),
[`espn_college_baseball_game_play()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_play.md),
[`espn_college_baseball_game_play_personnel()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_play_personnel.md),
[`espn_college_baseball_game_player_box()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_player_box.md),
[`espn_college_baseball_game_rosters()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_rosters.md),
[`espn_college_baseball_game_situation()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_situation.md),
[`espn_college_baseball_game_team_leaders()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_leaders.md),
[`espn_college_baseball_game_team_linescores()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_linescores.md),
[`espn_college_baseball_game_team_records()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_records.md),
[`espn_college_baseball_game_team_roster()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_roster.md),
[`espn_college_baseball_game_team_roster_entry()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_roster_entry.md),
[`espn_college_baseball_game_team_score()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_score.md),
[`espn_college_baseball_game_team_statistics()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_statistics.md),
[`espn_college_baseball_leaders()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_leaders.md),
[`espn_college_baseball_news()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_news.md),
[`espn_college_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_pbp.md),
[`espn_college_baseball_player_awards()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_awards.md),
[`espn_college_baseball_player_box()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_box.md),
[`espn_college_baseball_player_career_stats()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_career_stats.md),
[`espn_college_baseball_player_eventlog()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_eventlog.md),
[`espn_college_baseball_player_gamelog()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_gamelog.md),
[`espn_college_baseball_player_info()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_info.md),
[`espn_college_baseball_player_seasons()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_seasons.md),
[`espn_college_baseball_player_splits()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_splits.md),
[`espn_college_baseball_player_statisticslog()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_statisticslog.md),
[`espn_college_baseball_scoreboard()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_scoreboard.md),
[`espn_college_baseball_season_group()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_group.md),
[`espn_college_baseball_season_group_children()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_group_children.md),
[`espn_college_baseball_season_group_teams()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_group_teams.md),
[`espn_college_baseball_season_groups()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_groups.md),
[`espn_college_baseball_season_info()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_info.md),
[`espn_college_baseball_season_leaders()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_leaders.md),
[`espn_college_baseball_season_ranking()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_ranking.md),
[`espn_college_baseball_season_rankings()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_rankings.md),
[`espn_college_baseball_season_type()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_type.md),
[`espn_college_baseball_season_types()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_types.md),
[`espn_college_baseball_season_week()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_week.md),
[`espn_college_baseball_season_weeks()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_season_weeks.md),
[`espn_college_baseball_seasons()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_seasons.md),
[`espn_college_baseball_standings()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_standings.md),
[`espn_college_baseball_team()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team.md),
[`espn_college_baseball_team_box()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_box.md),
[`espn_college_baseball_team_leaders()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_leaders.md),
[`espn_college_baseball_team_news()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_news.md),
[`espn_college_baseball_team_record()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_record.md),
[`espn_college_baseball_team_record_detail()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_record_detail.md),
[`espn_college_baseball_team_roster()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_roster.md),
[`espn_college_baseball_team_schedule()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_schedule.md),
[`espn_college_baseball_team_season_profile()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_season_profile.md),
[`espn_college_baseball_team_season_roster()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_season_roster.md),
[`espn_college_baseball_team_season_statistics()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_season_statistics.md),
[`espn_college_baseball_teams()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_teams.md),
[`espn_college_baseball_tournament()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_tournament.md),
[`espn_college_baseball_tournament_season()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_tournament_season.md),
[`espn_college_baseball_tournament_seasons()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_tournament_seasons.md),
[`espn_college_baseball_tournaments()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_tournaments.md),
[`espn_college_baseball_venues()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_venues.md),
[`espn_college_baseball_week_ranking()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_week_ranking.md),
[`espn_college_baseball_week_rankings()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_week_rankings.md)

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_college_baseball_player_overview(athlete_id = "83667", season = 2025))
#> $Statistics
#> ── ESPN COLLEGE-BASEBALL Athlete Overview Statistics from ESPN.com ─────
#> ℹ Data updated: 2026-12-25 11:51:44 UTC
#> # A tibble: 0 × 0
#> 
#> $NextGame
#> ── ESPN COLLEGE-BASEBALL Athlete Overview NextGame from ESPN.com ───────
#> ℹ Data updated: 2026-12-25 11:51:44 UTC
#> # A tibble: 0 × 0
#> 
#> $Last5Games
#> ── ESPN COLLEGE-BASEBALL Athlete Overview Last5Games from ESPN.com ─────
#> ℹ Data updated: 2026-12-25 11:51:44 UTC
#> # A tibble: 0 × 0
#> 
#> $Headlines
#> ── ESPN COLLEGE-BASEBALL Athlete Overview Headlines from ESPN.com ──────
#> ℹ Data updated: 2026-12-25 11:51:44 UTC
#> # A tibble: 0 × 0
#> 
#> $FantasyOutlook
#> ── ESPN COLLEGE-BASEBALL Athlete Overview FantasyOutlook from ESPN.com ─
#> ℹ Data updated: 2026-12-25 11:51:44 UTC
#> # A tibble: 0 × 0
#> 
# }
```
