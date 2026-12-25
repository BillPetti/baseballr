# **baseballr Data Loader Overview**

- [`load_umpire_ids()`](https://billpetti.github.io/baseballr/reference/load_umpire_ids.md):
  Load every MLB game's umpires and their MLBAM ids, 1988 onward.

- [`load_game_info_sup()`](https://billpetti.github.io/baseballr/reference/load_game_info_sup.md):
  Download a data frame of supplemental data about MLB games since 2008.

- [`load_ncaa_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_pbp.md):
  Load cleaned NCAA baseball play-by-play data from the baseballr data
  repo.

- [`load_ncaa_baseball_schedule()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_schedule.md):
  Load cleaned NCAA baseball schedule from the baseballr data repo.

- [`load_ncaa_baseball_season_ids()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_season_ids.md):
  Load cleaned NCAA men's college baseball season IDs from the baseballr
  data repo.

- [`load_ncaa_baseball_teams()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_teams.md):
  Load cleaned NCAA men's college baseball teams from the baseballr data
  repo.

- [`load_ncaa_baseball_games()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_games.md),
  [`load_ncaa_baseball_linescore()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_linescore.md),
  [`load_ncaa_baseball_player_stats()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_player_stats.md),
  [`load_ncaa_baseball_rosters()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_rosters.md),
  [`load_ncaa_baseball_situational_stats()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_situational_stats.md),
  [`load_ncaa_baseball_team_stats()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_team_stats.md):
  NCAA baseball games, line scores, box scores and rosters by season.

- [`load_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/load_mlb_pbp.md),
  [`load_mlb_pitches()`](https://billpetti.github.io/baseballr/reference/load_mlb_pitches.md),
  [`load_mlb_runners()`](https://billpetti.github.io/baseballr/reference/load_mlb_runners.md),
  [`load_mlb_schedule()`](https://billpetti.github.io/baseballr/reference/load_mlb_schedule.md),
  [`load_mlb_statcast()`](https://billpetti.github.io/baseballr/reference/load_mlb_statcast.md):
  MLB play-by-play (plate appearances, pitches, runner movements),
  schedules and Statcast pitches by season.

- [`load_mlb_team_aliases()`](https://billpetti.github.io/baseballr/reference/load_mlb_team_aliases.md):
  every other source's ids and names for each MLB team, keyed on the
  ESPN team id.

- [`load_lahman()`](https://billpetti.github.io/baseballr/reference/load_lahman.md):
  any table of the Lahman Baseball Database, 1871 to 2025.

- [`load_mlb_retrosheet()`](https://billpetti.github.io/baseballr/reference/load_mlb_retrosheet.md):
  Retrosheet's games, box scores and play-by-play.

- [`load_mlb_savant_leaderboard()`](https://billpetti.github.io/baseballr/reference/load_mlb_savant_leaderboard.md):
  any of 36 Baseball Savant leaderboards by season.

- [`load_mlb_team_ids()`](https://billpetti.github.io/baseballr/reference/load_mlb_team_ids.md):
  the ids each data source uses for a team, by season since 1871.

- [`load_mlb_leverage_index()`](https://billpetti.github.io/baseballr/reference/load_mlb_leverage_index.md),
  [`load_mlb_oaa_direction()`](https://billpetti.github.io/baseballr/reference/load_mlb_oaa_direction.md)
  and the other pre-computed model tables in
  [mlb_model_loaders](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md).

## Details

### **baseballr Data**

These functions load cleaned MLB and NCAA baseball data from the
baseballr data repository.
