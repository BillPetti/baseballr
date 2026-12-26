# **Get ESPN MLB Athlete Stats**

**Get ESPN MLB Athlete Stats**

**Get ESPN MLB Athlete Stats**

## Usage

``` r
espn_mlb_player_stats_v3(athlete_id, season = most_recent_mlb_season(), ...)
```

## Arguments

- athlete_id:

  ESPN athlete identifier (character or numeric).

- season:

  Season year (numeric). Defaults to the most recent MLB season.

- ...:

  Additional arguments; currently unused.

## Value

A named list of tibbles, one per category ESPN sends, named as ESPN
names it: `Career Batting`, `Postseason Batting`, `Expanded Batting` and
`Advanced Batting` for a hitter, for example. Each has one row per
season and team, for the player's whole career whichever `season` is
asked for. `General`, `Offensive`, `Defensive`, `Rebounding`, `Shooting`
and `Misc` are always in the list too, as empty tibbles: ESPN has no
such categories for baseball.

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season (4-digit year). |
| team_id | character | ESPN identifier of the team. |
| team_slug | character | Name of the team as in ESPN's web addresses, such as 'new-york-yankees'. |
| position | character | Abbreviation of the player's position. |

plus one numeric column per statistic of the category, such as
`games_played` and `home_runs`.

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
[`espn_mlb_player_overview()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_overview.md),
[`espn_mlb_player_seasons()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_seasons.md),
[`espn_mlb_player_splits()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_splits.md),
[`espn_mlb_player_statisticslog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_statisticslog.md),
[`espn_mlb_player_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_stats.md),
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
  espn_mlb_player_stats_v3(athlete_id = "33192", season = 2024)
#> $`Career Batting`
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 11 × 22
#>    season team_id team_slug    position games_played at_bats  runs  hits
#>     <int> <chr>   <chr>        <chr>           <dbl>   <dbl> <dbl> <dbl>
#>  1   2016 10      new-york-ya… RF                 27      84    10    15
#>  2   2017 10      new-york-ya… RF                155     542   128   154
#>  3   2018 10      new-york-ya… RF                112     413    77   115
#>  4   2019 10      new-york-ya… RF                102     378    75   103
#>  5   2020 10      new-york-ya… RF                 28     101    23    26
#>  6   2021 10      new-york-ya… RF                148     550    89   158
#>  7   2022 10      new-york-ya… RF                157     570   133   177
#>  8   2023 10      new-york-ya… RF                106     367    79    98
#>  9   2024 10      new-york-ya… RF                158     559   122   180
#> 10   2025 10      new-york-ya… RF                152     541   137   179
#> 11   2026 10      new-york-ya… RF                 66     237    45    57
#> # ℹ 14 more variables: doubles <dbl>, triples <dbl>, home_runs <dbl>,
#> #   rbi <dbl>, walks <dbl>, hit_by_pitch <dbl>, strikeouts <dbl>,
#> #   stolen_bases <dbl>, caught_stealing <dbl>, avg <dbl>,
#> #   on_base_pct <dbl>, slug_avg <dbl>, ops <dbl>, warbr <dbl>
#> 
#> $`Postseason Batting`
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 8 × 21
#>   season team_id team_slug     position games_played at_bats  runs  hits
#>    <int> <chr>   <chr>         <chr>           <dbl>   <dbl> <dbl> <dbl>
#> 1   2017 10      new-york-yan… RF                 13      48     9     9
#> 2   2018 10      new-york-yan… RF                  5      19     6     8
#> 3   2019 10      new-york-yan… RF                  9      34     6     9
#> 4   2020 10      new-york-yan… RF                  7      30     3     4
#> 5   2021 10      new-york-yan… RF                  1       4     0     1
#> 6   2022 10      new-york-yan… RF                  9      36     5     5
#> 7   2024 10      new-york-yan… RF                 14      49     8     9
#> 8   2025 10      new-york-yan… RF                  7      26     5    13
#> # ℹ 13 more variables: doubles <dbl>, triples <dbl>, home_runs <dbl>,
#> #   rbi <dbl>, walks <dbl>, hit_by_pitch <dbl>, strikeouts <dbl>,
#> #   stolen_bases <dbl>, caught_stealing <dbl>, avg <dbl>,
#> #   on_base_pct <dbl>, slug_avg <dbl>, ops <dbl>
#> 
#> $`Expanded Batting`
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 11 × 17
#>    season team_id team_slug        position plate_appearances pitches
#>     <int> <chr>   <chr>            <chr>                <dbl>   <dbl>
#>  1   2016 10      new-york-yankees RF                      95     408
#>  2   2017 10      new-york-yankees RF                     678    2989
#>  3   2018 10      new-york-yankees RF                     498    2124
#>  4   2019 10      new-york-yankees RF                     447    1914
#>  5   2020 10      new-york-yankees RF                     114     487
#>  6   2021 10      new-york-yankees RF                     633    2662
#>  7   2022 10      new-york-yankees RF                     696    2906
#>  8   2023 10      new-york-yankees RF                     458    1901
#>  9   2024 10      new-york-yankees RF                     704    2885
#> 10   2025 10      new-york-yankees RF                     679    2631
#> 11   2026 10      new-york-yankees RF                     285    1217
#> # ℹ 11 more variables: pitches_per_plate_appearance <dbl>,
#> #   extra_base_hits <dbl>, total_bases <dbl>, intentional_walks <dbl>,
#> #   hit_by_pitch <dbl>, gid_ps <dbl>, sac_hits <dbl>, sac_flies <dbl>,
#> #   stolen_bases <dbl>, caught_stealing <dbl>, stolen_base_pct <dbl>
#> 
#> $`Advanced Batting`
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 11 × 16
#>    season team_id team_slug        position warbr off_warbr runs_created
#>     <int> <chr>   <chr>            <chr>    <dbl>     <dbl>        <dbl>
#>  1   2016 10      new-york-yankees RF        -0.4      -0.3          6.9
#>  2   2017 10      new-york-yankees RF         8.1       7.2        138. 
#>  3   2018 10      new-york-yankees RF         5.5       3.9         84.8
#>  4   2019 10      new-york-yankees RF         5.4       3.4         74.9
#>  5   2020 10      new-york-yankees RF         1         0.7         16.7
#>  6   2021 10      new-york-yankees RF         5.9       5          108. 
#>  7   2022 10      new-york-yankees RF        10.6      10.4        157. 
#>  8   2023 10      new-york-yankees RF         4.5       4.8         91  
#>  9   2024 10      new-york-yankees RF        10.8      11.7        165. 
#> 10   2025 10      new-york-yankees RF         9.7       9.4        158  
#> 11   2026 10      new-york-yankees RF         1.9       1.8         42.1
#> # ℹ 9 more variables: runs_created_per27outs <dbl>,
#> #   isolated_power <dbl>, secondary_avg <dbl>,
#> #   at_bats_per_home_run <dbl>, walks_per_plate_appearance <dbl>,
#> #   walk_to_strikeout_ratio <dbl>, ground_balls <dbl>, fly_balls <dbl>,
#> #   ground_to_fly_ratio <dbl>
#> 
#> $General
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 0 × 0
#> 
#> $Offensive
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 0 × 0
#> 
#> $Defensive
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 0 × 0
#> 
#> $Rebounding
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 0 × 0
#> 
#> $Shooting
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 0 × 0
#> 
#> $Misc
#> ── ESPN MLB Athlete Stats from ESPN.com ───────────── baseballr 2.1.0 ──
#> ℹ Data updated: 2026-12-26 09:51:08 UTC
#> # A tibble: 0 × 0
#> 
# }
```
