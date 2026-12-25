# **Get ESPN MLB Athlete Overview**

**Get ESPN MLB Athlete Overview**

**Get ESPN MLB Athlete Overview**

## Usage

``` r
espn_mlb_player_overview(athlete_id, season = most_recent_mlb_season(), ...)
```

## Arguments

- athlete_id:

  ESPN athlete identifier (character or numeric).

- season:

  Season year (numeric). ESPN's overview shows the player as of today
  whichever season is asked for;
  [`espn_mlb_player_gamelog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_gamelog.md)
  has past seasons. Defaults to the most recent MLB season.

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

Other ESPN MLB Functions:
[`espn_mlb`](https://billpetti.github.io/baseballr/reference/espn_mlb.md),
[`espn_mlb_athletes_index()`](https://billpetti.github.io/baseballr/reference/espn_mlb_athletes_index.md),
[`espn_mlb_award()`](https://billpetti.github.io/baseballr/reference/espn_mlb_award.md),
[`espn_mlb_betting()`](https://billpetti.github.io/baseballr/reference/espn_mlb_betting.md),
[`espn_mlb_calendar()`](https://billpetti.github.io/baseballr/reference/espn_mlb_calendar.md),
[`espn_mlb_coach()`](https://billpetti.github.io/baseballr/reference/espn_mlb_coach.md),
[`espn_mlb_coach_record()`](https://billpetti.github.io/baseballr/reference/espn_mlb_coach_record.md),
[`espn_mlb_coach_season()`](https://billpetti.github.io/baseballr/reference/espn_mlb_coach_season.md),
[`espn_mlb_coaches()`](https://billpetti.github.io/baseballr/reference/espn_mlb_coaches.md),
[`espn_mlb_conferences()`](https://billpetti.github.io/baseballr/reference/espn_mlb_conferences.md),
[`espn_mlb_draft()`](https://billpetti.github.io/baseballr/reference/espn_mlb_draft.md),
[`espn_mlb_draft_athlete_detail()`](https://billpetti.github.io/baseballr/reference/espn_mlb_draft_athlete_detail.md),
[`espn_mlb_draft_athletes()`](https://billpetti.github.io/baseballr/reference/espn_mlb_draft_athletes.md),
[`espn_mlb_draft_pick()`](https://billpetti.github.io/baseballr/reference/espn_mlb_draft_pick.md),
[`espn_mlb_draft_rounds()`](https://billpetti.github.io/baseballr/reference/espn_mlb_draft_rounds.md),
[`espn_mlb_draft_status()`](https://billpetti.github.io/baseballr/reference/espn_mlb_draft_status.md),
[`espn_mlb_franchise()`](https://billpetti.github.io/baseballr/reference/espn_mlb_franchise.md),
[`espn_mlb_franchises()`](https://billpetti.github.io/baseballr/reference/espn_mlb_franchises.md),
[`espn_mlb_freeagents()`](https://billpetti.github.io/baseballr/reference/espn_mlb_freeagents.md),
[`espn_mlb_futures()`](https://billpetti.github.io/baseballr/reference/espn_mlb_futures.md),
[`espn_mlb_game_all()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_all.md),
[`espn_mlb_game_broadcasts()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_broadcasts.md),
[`espn_mlb_game_endpoints`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_endpoints.md),
[`espn_mlb_game_info()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_info.md),
[`espn_mlb_game_odds()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_odds.md),
[`espn_mlb_game_official_detail()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_official_detail.md),
[`espn_mlb_game_officials()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_officials.md),
[`espn_mlb_game_play()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_play.md),
[`espn_mlb_game_play_personnel()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_play_personnel.md),
[`espn_mlb_game_player_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_player_box.md),
[`espn_mlb_game_powerindex()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_powerindex.md),
[`espn_mlb_game_predictor()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_predictor.md),
[`espn_mlb_game_probabilities()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_probabilities.md),
[`espn_mlb_game_probables()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_probables.md),
[`espn_mlb_game_propbets()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_propbets.md),
[`espn_mlb_game_rosters()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_rosters.md),
[`espn_mlb_game_situation()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_situation.md),
[`espn_mlb_game_team_leaders()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_leaders.md),
[`espn_mlb_game_team_linescores()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_linescores.md),
[`espn_mlb_game_team_records()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_records.md),
[`espn_mlb_game_team_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_roster.md),
[`espn_mlb_game_team_roster_entry()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_roster_entry.md),
[`espn_mlb_game_team_score()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_score.md),
[`espn_mlb_game_team_statistics()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_statistics.md),
[`espn_mlb_injuries()`](https://billpetti.github.io/baseballr/reference/espn_mlb_injuries.md),
[`espn_mlb_leaders()`](https://billpetti.github.io/baseballr/reference/espn_mlb_leaders.md),
[`espn_mlb_news()`](https://billpetti.github.io/baseballr/reference/espn_mlb_news.md),
[`espn_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_pbp.md),
[`espn_mlb_player_awards()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_awards.md),
[`espn_mlb_player_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_box.md),
[`espn_mlb_player_career_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_career_stats.md),
[`espn_mlb_player_contract()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_contract.md),
[`espn_mlb_player_contracts()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_contracts.md),
[`espn_mlb_player_endpoints`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_endpoints.md),
[`espn_mlb_player_eventlog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_eventlog.md),
[`espn_mlb_player_eventlog_v2()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_eventlog_v2.md),
[`espn_mlb_player_gamelog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_gamelog.md),
[`espn_mlb_player_info()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_info.md),
[`espn_mlb_player_seasons()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_seasons.md),
[`espn_mlb_player_splits()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_splits.md),
[`espn_mlb_player_statisticslog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_statisticslog.md),
[`espn_mlb_player_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_stats.md),
[`espn_mlb_player_stats_v3()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_stats_v3.md),
[`espn_mlb_position()`](https://billpetti.github.io/baseballr/reference/espn_mlb_position.md),
[`espn_mlb_positions()`](https://billpetti.github.io/baseballr/reference/espn_mlb_positions.md),
[`espn_mlb_powerindex()`](https://billpetti.github.io/baseballr/reference/espn_mlb_powerindex.md),
[`espn_mlb_scoreboard()`](https://billpetti.github.io/baseballr/reference/espn_mlb_scoreboard.md),
[`espn_mlb_season_awards()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_awards.md),
[`espn_mlb_season_draft()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_draft.md),
[`espn_mlb_season_group()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_group.md),
[`espn_mlb_season_group_children()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_group_children.md),
[`espn_mlb_season_group_teams()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_group_teams.md),
[`espn_mlb_season_groups()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_groups.md),
[`espn_mlb_season_info()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_info.md),
[`espn_mlb_season_leaders()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_leaders.md),
[`espn_mlb_season_ranking()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_ranking.md),
[`espn_mlb_season_rankings()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_rankings.md),
[`espn_mlb_season_type()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_type.md),
[`espn_mlb_season_types()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_types.md),
[`espn_mlb_season_week()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_week.md),
[`espn_mlb_season_weeks()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_weeks.md),
[`espn_mlb_seasons()`](https://billpetti.github.io/baseballr/reference/espn_mlb_seasons.md),
[`espn_mlb_standings()`](https://billpetti.github.io/baseballr/reference/espn_mlb_standings.md),
[`espn_mlb_team()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team.md),
[`espn_mlb_team_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_box.md),
[`espn_mlb_team_current_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_current_roster.md),
[`espn_mlb_team_depthchart()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_depthchart.md),
[`espn_mlb_team_endpoints`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_endpoints.md),
[`espn_mlb_team_injuries()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_injuries.md),
[`espn_mlb_team_leaders()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_leaders.md),
[`espn_mlb_team_news()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_news.md),
[`espn_mlb_team_odds_records()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_odds_records.md),
[`espn_mlb_team_record()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_record.md),
[`espn_mlb_team_record_detail()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_record_detail.md),
[`espn_mlb_team_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_roster.md),
[`espn_mlb_team_schedule()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_schedule.md),
[`espn_mlb_team_season_profile()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_season_profile.md),
[`espn_mlb_team_season_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_season_roster.md),
[`espn_mlb_team_season_statistics()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_season_statistics.md),
[`espn_mlb_team_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_stats.md),
[`espn_mlb_teams()`](https://billpetti.github.io/baseballr/reference/espn_mlb_teams.md),
[`espn_mlb_tournament()`](https://billpetti.github.io/baseballr/reference/espn_mlb_tournament.md),
[`espn_mlb_tournament_season()`](https://billpetti.github.io/baseballr/reference/espn_mlb_tournament_season.md),
[`espn_mlb_tournament_seasons()`](https://billpetti.github.io/baseballr/reference/espn_mlb_tournament_seasons.md),
[`espn_mlb_tournaments()`](https://billpetti.github.io/baseballr/reference/espn_mlb_tournaments.md),
[`espn_mlb_transactions()`](https://billpetti.github.io/baseballr/reference/espn_mlb_transactions.md),
[`espn_mlb_venues()`](https://billpetti.github.io/baseballr/reference/espn_mlb_venues.md),
[`espn_mlb_week_ranking()`](https://billpetti.github.io/baseballr/reference/espn_mlb_week_ranking.md),
[`espn_mlb_week_rankings()`](https://billpetti.github.io/baseballr/reference/espn_mlb_week_rankings.md),
[`espn_mlb_wp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_wp.md)

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  espn_mlb_player_overview(athlete_id = "33192", season = 2024)
#> $Statistics
#> ── ESPN MLB Athlete Overview Statistics from ESPN.com ──────────────────
#> ℹ Data updated: 2026-12-25 11:52:28 UTC
#> # A tibble: 2 × 11
#>   split_name  games_played at_bats  runs  hits doubles triples home_runs
#>   <chr>              <dbl>   <dbl> <dbl> <dbl>   <dbl>   <dbl>     <dbl>
#> 1 Regular Se…           66     237    45    57      10       0        18
#> 2 Career              1211    4342   918  1262     213       7       386
#> # ℹ 3 more variables: rbi <dbl>, walks <dbl>, strikeouts <dbl>
#> 
#> $NextGame
#> ── ESPN MLB Athlete Overview NextGame from ESPN.com ────────────────────
#> ℹ Data updated: 2026-12-25 11:52:28 UTC
#> # A tibble: 1 × 4
#>   id        date                          name                short_name
#>   <chr>     <chr>                         <chr>               <chr>     
#> 1 401907987 2026-10-08T00:00:00.000+00:00 Tampa Bay Rays at … TB @ NYY  
#> 
#> $Last5Games
#> ── ESPN MLB Athlete Overview Last5Games from ESPN.com ──────────────────
#> ℹ Data updated: 2026-12-25 11:52:28 UTC
#> # A tibble: 5 × 33
#>   id     at_vs game_date score home_team_id away_team_id home_team_score
#>   <chr>  <chr> <chr>     <chr> <chr>        <chr>        <chr>          
#> 1 40181… @     2026-09-… 5-4 … 9            10           5              
#> 2 40181… @     2026-09-… 8-3   9            10           3              
#> 3 40181… vs    2026-09-… 2-0   10           21           2              
#> 4 40181… vs    2026-09-… 12-2  10           21           2              
#> 5 40181… vs    2026-09-… 6-4   10           21           6              
#> # ℹ 26 more variables: away_team_score <chr>, game_result <chr>,
#> #   league_name <chr>, league_abbreviation <chr>,
#> #   league_short_name <chr>, team_id <chr>, team_uid <chr>,
#> #   team_abbreviation <chr>, team_logo <chr>, team_is_all_star <chr>,
#> #   opponent_id <chr>, opponent_uid <chr>, opponent_display_name <chr>,
#> #   opponent_abbreviation <chr>, opponent_logo <chr>,
#> #   opponent_logo_dark <chr>, event_id <chr>, at_bats <dbl>, …
#> 
#> $Headlines
#> ── ESPN MLB Athlete Overview Headlines from ESPN.com ───────────────────
#> ℹ Data updated: 2026-12-25 11:52:28 UTC
#> # A tibble: 13 × 5
#>    headline                           description published byline type 
#>    <chr>                              <chr>       <chr>     <chr>  <chr>
#>  1 Who has won the MLB MVP Award? Al… MLB's MVP … 2026-11-… Keith… Story
#>  2 Who has won MLB Rookie of the Yea… MLB's Rook… 2026-11-… Keith… Story
#>  3 Yankees, Brian Cashman reach cont… Yankees GM… 2026-10-… Jorge… Head…
#>  4 As Yankees fall short again, Aaro… Aaron Judg… 2026-10-… Jorge… Head…
#>  5 Aaron Judge not on Yankees' roste… Aaron Judg… 2026-10-… Jorge… Head…
#>  6 Yankees waiting to decide on Aaro… The Yankee… 2026-10-… Jorge… Head…
#>  7 MLB playoffs: Judge or no Judge, … With or wi… 2026-10-… Jeff … Story
#>  8 Aaron Judge won't play ALWCS; Gia… Aaron Judg… 2026-09-… Jorge… Head…
#>  9 Fantasy baseball: Which hitters a… Eric Karab… 2026-09-… Eric … Story
#> 10 Aaron Judge takes BP as Yankees' … Aaron Judg… 2026-09-… Jorge… Head…
#> 11 MLB playoffs 2026: 5 questions fo… From an in… 2026-09-… Jorge… Story
#> 12 Dodgers' Ohtani 1st to top MLB je… The Dodger… 2026-09-… NA     Head…
#> 13 Yankees' Boone says he spoke with… Aaron Boon… 2026-09-… Jorge… Head…
#> 
#> $FantasyOutlook
#> ── ESPN MLB Athlete Overview FantasyOutlook from ESPN.com ──────────────
#> ℹ Data updated: 2026-12-25 11:52:28 UTC
#> # A tibble: 1 × 3
#>   outlook                                             headline published
#>   <chr>                                               <chr>    <chr>    
#> 1 Judge missed more than three months during the sea… "Yankee… Wed Nov …
#> 
# }
```
