# Changelog

## baseballr 2.1.0

### New features

- [`load_lahman()`](https://billpetti.github.io/baseballr/reference/load_lahman.md):
  any of the 27 tables of the Lahman Baseball Database, 2025 edition
  (season batting, pitching and fielding from 1871, with teams,
  managers, awards, Hall of Fame voting and the postseason, Negro
  Leagues included), e.g. `load_lahman("batting")`. It reads the
  `mlb_lahman` sportsdataverse-data release, the files
  sportsdataverse-py’s `load_mlb_lahman_*()` functions read, and needs
  the arrow package. The data is copyright SABR and licensed CC BY-SA
  3.0, separately from the package: credit SABR and share adaptations
  under the same license.
- [`load_mlb_retrosheet()`](https://billpetti.github.io/baseballr/reference/load_mlb_retrosheet.md):
  21 Retrosheet tables, e.g.
  `load_mlb_retrosheet("batting", seasons = 2024)`. Player and team game
  lines and parsed play-by-play come one file per season; game logs,
  games, rosters, schedules, parks, umpires, transactions and the rest
  are one file each. It reads the `mlb_retrosheet` sportsdataverse-data
  release and needs the arrow package. The information was obtained free
  of charge from and is copyrighted by Retrosheet. Interested parties
  may contact Retrosheet at “www.retrosheet.org”.
- [`load_mlb_savant_leaderboard()`](https://billpetti.github.io/baseballr/reference/load_mlb_savant_leaderboard.md):
  36 Baseball Savant leaderboards by season, from the `mlb_savant_*`
  sportsdataverse-data releases, e.g.
  `load_mlb_savant_leaderboard("bat_tracking", seasons = 2025)`.
- [`load_mlb_team_ids()`](https://billpetti.github.io/baseballr/reference/load_mlb_team_ids.md):
  the Lahman, Baseball Reference and Retrosheet ids of every team since
  1871, with the MLB and ESPN ids of today’s 30 franchises. It is
  adapted from the Lahman Baseball Database (copyright SABR, CC BY-SA
  3.0) and needs the arrow package.
- [`statcast_spin_direction_comparison()`](https://billpetti.github.io/baseballr/reference/statcast_spin_direction_comparison.md):
  how far apart the spin directions of two of a pitcher’s pitches are,
  measured and inferred from movement, for each pitcher of a season
  (2020+).
- The MLB model-table loaders take `season_type = "regular"` (default)
  or `"postseason"`:
  [`load_mlb_expected_stats()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md),
  [`load_mlb_expected_hr()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md),
  [`load_mlb_stuff_plus()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md),
  [`load_mlb_command_plus()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md),
  [`load_mlb_xera()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md),
  [`load_mlb_oaa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md),
  [`load_mlb_oaa_direction()`](https://billpetti.github.io/baseballr/reference/load_mlb_oaa_direction.md)
  and
  [`load_mlb_catcher_framing()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md).
  The producer builds each table per season type from Savant’s
  `game_type` (sportsdataverse-py `season_type=`). The regular-season
  tables keep their asset names and count regular-season games only
  (before the December 2026 rebuild they also counted spring training,
  exhibitions and the postseason); the postseason tables are the new
  `{stem}_postseason_{season}` assets in the same release tags. Both are
  published for every season from 2015.
  [`load_mlb_catcher_framing()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
  gains the rebuild’s `abs_era` column, `TRUE` from 2026, when
  ball-strike challenges began. Parity with sportsdataverse-py is tested
  on a shared URL fixture.
- [`load_mlb_oaa_direction()`](https://billpetti.github.io/baseballr/reference/load_mlb_oaa_direction.md)
  documents `position` as Savant’s `hit_location` (2 = catcher … 9 =
  right field; balls the pitcher fields are not scored).
- [`load_mlb_groups()`](https://billpetti.github.io/baseballr/reference/load_mlb_groups.md),
  [`load_mlb_group_seasons()`](https://billpetti.github.io/baseballr/reference/load_mlb_group_seasons.md),
  [`load_mlb_group_aliases()`](https://billpetti.github.io/baseballr/reference/load_mlb_group_aliases.md),
  [`load_mlb_team_group_seasons()`](https://billpetti.github.io/baseballr/reference/load_mlb_team_group_seasons.md)
  and their `load_ncaa_baseball_*()` twins — season-by-season league /
  division / conference reference tables from the `mlb_groups` and
  `ncaa_baseball_groups` sportsdataverse-data releases: each group’s
  name and parent as of every season, every source’s ids and names for
  it, and each team’s affiliation by season (MLB 1901+, NCAA baseball
  2010+).
- [`load_mlb_park_dimensions()`](https://billpetti.github.io/baseballr/reference/load_mlb_park_dimensions.md)
  — every MLB venue’s fence distances (feet, at MLB’s seven markers),
  capacity, turf, roof, azimuth, elevation and location by season,
  2001+, from the `mlb_parks` sportsdataverse-data release. Built from
  the MLB Stats API with cited corrections for fence moves the API lags
  or misses. `venue_id` is an integer, as in
  [`load_mlb_schedule()`](https://billpetti.github.io/baseballr/reference/load_mlb_schedule.md).
- [`load_mlb_park_outlines()`](https://billpetti.github.io/baseballr/reference/load_mlb_park_outlines.md)
  — the shape of the outfield wall at 21 MLB parks, one point every half
  degree from foul line to foul line, in feet from home plate, with the
  seasons each outline holds for. From the `mlb_parks`
  sportsdataverse-data release, measured in USGS airborne lidar and good
  to about 3 feet. `x_ft` and `y_ft` are ready to draw with
  [`ggplot2::geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html).
- Release loaders, all but
  [`load_mlb_oaa_direction()`](https://billpetti.github.io/baseballr/reference/load_mlb_oaa_direction.md)
  already in sportsdataverse-py, reading the `.rds` of the same
  sportsdataverse-data releases it reads as `.parquet`:
  - [`load_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/load_mlb_pbp.md),
    [`load_mlb_pitches()`](https://billpetti.github.io/baseballr/reference/load_mlb_pitches.md),
    [`load_mlb_runners()`](https://billpetti.github.io/baseballr/reference/load_mlb_runners.md),
    [`load_mlb_schedule()`](https://billpetti.github.io/baseballr/reference/load_mlb_schedule.md)
    (1988+) and
    [`load_mlb_statcast()`](https://billpetti.github.io/baseballr/reference/load_mlb_statcast.md)
    (2015+): MLB plate appearances, pitches, runner movements, schedules
    and Statcast pitches by season.
    [`load_mlb_statcast()`](https://billpetti.github.io/baseballr/reference/load_mlb_statcast.md)
    returns the runner ids `on_1b`, `on_2b` and `on_3b` as integers (the
    release stores doubles).
    [`load_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/load_mlb_pbp.md)
    has each play’s `game_type` (`R` for the regular season).
    [`load_mlb_pitches()`](https://billpetti.github.io/baseballr/reference/load_mlb_pitches.md)
    marks pitches that look made up in MLB’s feed, in some games of 1988
    to 1999 (`is_placeholder`): leave those rows out of pitch counts. It
    also has each ball-strike (ABS) challenge from 2026 on: the team
    (`abs_challenge_team_id`), the player (`abs_challenge_player_id`)
    and whether the call changed (`abs_challenge_overturned`).
  - [`load_mlb_team_aliases()`](https://billpetti.github.io/baseballr/reference/load_mlb_team_aliases.md):
    every CBS, Fox, MLB and Yahoo id and name for each MLB team, keyed
    on the ESPN team id (`team_id` stays character).
  - [`load_mlb_leverage_index()`](https://billpetti.github.io/baseballr/reference/load_mlb_leverage_index.md)
    and
    [`load_mlb_oaa_direction()`](https://billpetti.github.io/baseballr/reference/load_mlb_oaa_direction.md)
    (both 2015+): the leverage index by win-expectancy state bucket, and
    outs above average split into `in` / `back` / `lateral`.
  - [`load_mlb_we_table()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
    and
    [`load_mlb_leverage_index()`](https://billpetti.github.io/baseballr/reference/load_mlb_leverage_index.md):
    the release files were rebuilt in December 2026 with extra innings
    apart from the 9th (`inning_capped` 10) and a `scheduled_innings`
    column, 7 for most doubleheader games of 2020 and 2021. Join on it
    too.
  - [`load_ncaa_baseball_games()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_games.md),
    [`load_ncaa_baseball_linescore()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_linescore.md),
    [`load_ncaa_baseball_player_stats()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_player_stats.md),
    [`load_ncaa_baseball_situational_stats()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_situational_stats.md),
    [`load_ncaa_baseball_team_stats()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_team_stats.md)
    (2012+) and
    [`load_ncaa_baseball_rosters()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_rosters.md)
    (2011+): NCAA baseball box scores, line scores and rosters by
    season.
  - [`load_ncaa_baseball_teams()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_teams.md)
    gains a `seasons` argument (2011+): given seasons, it reads the
    per-season `ncaa_baseball_teams` release (`team_id`, `team_name`,
    `division`, `season`, with `team_id` character). The default
    `seasons = NULL` returns the all-years team lookup as before.

  Each documents its columns, and a parity test checks every release
  loader the two packages share (these, the model tables, the group and
  park tables and the NCAA play-by-play and schedule loaders) against
  sportsdataverse-py’s output for a pinned season: same columns in the
  same order, matching types, and (for a past season) the same row count
  and per-column null counts and sums.
- [`mlb_game_story()`](https://billpetti.github.io/baseballr/reference/mlb_game_story.md)
  — how the winner won it, in runs, for one or many MLB games: the
  starting pitchers’ and bullpens’ runs saved (RE24 against the season’s
  run-expectancy matrix, with the extra-inning automatic runner placed
  on 2nd) and the home-run and runners-in-scoring-position splits,
  ranked; the plate appearance with the largest win probability added
  (else the deciding score); runs by inning (extra innings keep their
  number); each side’s largest unanswered run; and each side’s top
  player by WPA. It reads the `mlb_pbp` and `mlb_schedules`
  sportsdataverse-data releases with
  [`load_mlb_wpa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
  and
  [`load_mlb_re24_matrix()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md),
  and returns the same frames as sportsdataverse-py’s
  [`mlb_game_story()`](https://billpetti.github.io/baseballr/reference/mlb_game_story.md);
  a parity test replays that function’s output on real games. It reads
  `mlb_wpa` files from before and after the win probability added fix of
  December 2026, which recomputed the values and put each on the plate
  appearance that made it. `summary` carries sportsdataverse-py’s
  `pbp_partial`, always `FALSE` for MLB; `periods_agree` is `FALSE` for
  a game whose plate appearances end on another score than its final.

### Bug fixes

- [`espn_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_pbp.md),
  [`espn_mlb_game_all()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_all.md)
  and their college baseball twins:

  - `away_team_record` is the away team’s overall record. It held the
    home team’s home record.
  - Each side’s columns follow ESPN’s home and away labels, so the light
    and dark logos stay right if ESPN lists the away team first.
  - `athlete_id_4` and `athlete_id_5` are new. ESPN lists the pitcher,
    the batter and up to three runners, and the runners past the first
    were lost. The help page called the pitcher the batter and is
    corrected.

- [`espn_mlb_wp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_wp.md)
  returns an empty data frame for a game without win probability. It
  returned ESPN’s whole response as a list.

- [`espn_mlb_team_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_stats.md)
  and
  [`espn_mlb_player_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_stats.md)
  accept `season_type = "Postseason"` in any case. Only the lower-case
  spelling reached the postseason; the others returned the regular
  season.

- [`espn_mlb_coaches()`](https://billpetti.github.io/baseballr/reference/espn_mlb_coaches.md),
  [`espn_mlb_venues()`](https://billpetti.github.io/baseballr/reference/espn_mlb_venues.md)
  and
  [`espn_mlb_seasons()`](https://billpetti.github.io/baseballr/reference/espn_mlb_seasons.md),
  with their college twins, no longer return only `NA`. ESPN now lists
  these as links. Coaches are read one by one (about 30 requests).
  Venues and seasons have a new `ref_url`, and seasons have a row each
  instead of one row in all.

- [`espn_mlb_venues()`](https://billpetti.github.io/baseballr/reference/espn_mlb_venues.md),
  [`espn_mlb_seasons()`](https://billpetti.github.io/baseballr/reference/espn_mlb_seasons.md),
  [`espn_mlb_athletes_index()`](https://billpetti.github.io/baseballr/reference/espn_mlb_athletes_index.md)
  and
  [`espn_mlb_leaders()`](https://billpetti.github.io/baseballr/reference/espn_mlb_leaders.md),
  with their college twins, fill the names and details that were `NA`:
  venue names and addresses, season dates, player names, positions and
  teams, and each leader’s name and team. ESPN sends links there, so
  these functions read the record behind each link, ten at a time. A
  link that fails is tried three times, then its details stay `NA` and
  one message counts the failures and says why. The players index takes
  about half a minute at its default limit of 5,000; `limit` reads
  fewer. ESPN does not send a venue’s `capacity`.

- [`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md),
  [`fg_fielder_leaders()`](https://billpetti.github.io/baseballr/reference/fg_fielder_leaders.md),
  [`fg_team_batter()`](https://billpetti.github.io/baseballr/reference/fg_team_batter.md),
  [`fg_team_pitcher()`](https://billpetti.github.io/baseballr/reference/fg_team_pitcher.md)
  and
  [`fg_team_fielder()`](https://billpetti.github.io/baseballr/reference/fg_team_fielder.md)
  send a range of seasons to FanGraphs the right way round:
  `startseason` and `endseason` were swapped in the request.
  [`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md)
  already had this fix, and a single season was never affected.

- [`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md)
  marks the right pitches in `final_pitch_game` and
  `final_pitch_inning`. The first flagged the last pitch of a game’s
  longest at-bat (every one of them, when several tied) instead of the
  last pitch of the game. The second missed the end of a game that
  finished in the top of an inning when another game followed it in the
  data. The run expectancy columns do not use either flag and are
  unchanged.

- **Behavior change:**
  [`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md)
  counts the runs that score on the last play of a half-inning. It took
  a half-inning’s runs from the score before each pitch, so
  `bat_score_end_inning` and `runs_to_end_inning` missed them, and run
  expectancies were slightly low: by 0.007 to 0.011 runs on average over
  the 24 base-out states in 2024, 2025 and 2026, and by 0.027 at most.
  `avg_re`, `next_avg_re`, `change_re`, `re24` and
  [`linear_weights_savant()`](https://billpetti.github.io/baseballr/reference/linear_weights_savant.md)
  move with it.

- [`label_statcast_imputed_data()`](https://billpetti.github.io/baseballr/reference/label_statcast_imputed_data.md)
  finds the default launch values Baseball Savant serves today. From
  2015 to 2019 balls in play that were not tracked have one of a few
  fixed speed and angle pairs, and Savant now gives them with whole
  angles (82.9 mph at -21 degrees where `statcast_impute` had 83 and
  -21). It labels 12,832 balls in play of 2015, up from 4,466, and 9,401
  of 2019, up from 4,486. Balls in play from 2020 on, when no such pairs
  are left, are never labeled.

- [`edge_code()`](https://billpetti.github.io/baseballr/reference/edge_code.md)
  reads heights written as `6' 2"`, the form
  [`mlb_people()`](https://billpetti.github.io/baseballr/reference/mlb_people.md)
  returns, as well as `6-2`. It used to make them `NA`, and with them
  the location of most pitches. It now warns about a height it can’t
  read.

- [`mlb_pbp()`](https://billpetti.github.io/baseballr/reference/mlb_pbp.md)
  and
  [`mlb_pbp_diff()`](https://billpetti.github.io/baseballr/reference/mlb_pbp_diff.md)
  mark the last pitch of every at-bat in `last.pitch.of.ab`. The column
  was `NA` for a whole at-bat when a substitution, pickoff or other
  event without a pitch number came up in it, about one at-bat in five
  (two in five since 2023). It also marked automatic balls and strikes,
  so an intentional walk without a pitch had four “last” pitches. Now
  every at-bat that has a pitch has exactly one `"true"`, its other
  pitches are `"false"`, and events that are not pitches are `NA`.

- [`mlb_pbp_diff()`](https://billpetti.github.io/baseballr/reference/mlb_pbp_diff.md)
  ties each event to its own at-bat by position, as
  [`mlb_pbp()`](https://billpetti.github.io/baseballr/reference/mlb_pbp.md)
  does. It matched them on end times, so a pitch without one was put in
  the next at-bat (mostly in 2010-2014 games), and two at-bats that
  ended at the same time had their rows doubled. It also left base
  runners off most events of an at-bat and, in some games, copied them
  from a later at-bat onto plays with the bases empty. Games whose feed
  has no end times (before

  2010. now work too. Its `count.balls.start` and `count.strikes.start`
        are the count before the pitch, as documented, not after it, and
        events without a pitch number are sorted in their place in the
        at-bat instead of last. Both functions now return the same rows,
        in the same order, for the same game.

- [`load_umpire_ids()`](https://billpetti.github.io/baseballr/reference/load_umpire_ids.md)
  (and its old name
  [`get_umpire_ids_petti()`](https://billpetti.github.io/baseballr/reference/get_umpire_ids_petti.md))
  no longer stops at 2022-09-07. It read a file that was last updated
  that day; it now reads the `mlb_officials` sportsdataverse-data
  release, which is updated through the season
  ([\#300](https://github.com/billpetti/baseballr/issues/300),
  [\#329](https://github.com/billpetti/baseballr/issues/329),
  [\#345](https://github.com/billpetti/baseballr/issues/345)). It gains
  a `seasons` argument (default 2008 onward, back to 1988) and
  `dbConnection` / `tablename`. The five columns keep their names, types
  and position codes, and `season` and `game_type` follow them. In the
  33,983 games both sources have, 99.6% of umpire assignments are the
  same. What changes in the rows:

  - The postseason is there for every season (the old file had it only
    for 2018 and 2019), and so are 616 regular-season games the old file
    missed.
  - Spring training, exhibition and All-Star games are gone, and so are
    eight more games that were never played or are not in MLB’s
    schedule.
  - A postponed game lists only the crew that worked it, not also the
    crew of the first date.
  - `game_date` is the official date. The old file dated 668 games in
    2020 to 2022 a day late.
  - A few names are spelled as MLB spells them now (“Alfonso Márquez”),
    so join on `id`.
  - When nothing can be read, the function warns and returns no rows. It
    used to return `NULL`, so check
    [`nrow()`](https://rdrr.io/r/base/nrow.html), not
    [`is.null()`](https://rdrr.io/r/base/NULL.html). A season that
    cannot be read is named in the warning, and the others are returned.

- [`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md),
  [`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md),
  [`fg_fielder_leaders()`](https://billpetti.github.io/baseballr/reference/fg_fielder_leaders.md)
  and the three `fg_team_*()` functions keep a documented column that is
  empty for every row in the request, as `NA`. Such a column was lost
  while the response was parsed.

- Every MLB model-table loader, and the
  [`load_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/load_mlb_pbp.md)
  / `_pitches()` / `_runners()` / `_schedule()` / `_statcast()` and
  `load_ncaa_baseball_*()` release loaders, now errors on anything in
  `...` (a misspelled argument, or `season_type` given by position)
  instead of silently ignoring it. A call such as
  `load_mlb_oaa(2024, con, "tbl")` never wrote to the database: the
  positional `dbConnection` and `tablename` fell into `...` and the data
  came back instead. It now errors; name them. The batter projection and
  the game-state tables are regular season only and take no
  `season_type`.

- The NCAA `.rds` release files read without the arrow package again
  ([\#457](https://github.com/billpetti/baseballr/issues/457)). Rebuilt
  on 2026-11-26/27, they stored their text columns as arrow vectors,
  which [`readRDS()`](https://rdrr.io/r/base/readRDS.html) returns empty
  in an R without arrow, so
  [`load_ncaa_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_pbp.md),
  [`load_ncaa_baseball_schedule()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_schedule.md)
  and the other NCAA release loaders returned an empty frame. They were
  republished as plain R vectors on 2026-12-04 (US Eastern) with the
  same data. A release `.rds` whose columns come back shorter than its
  rows is now left out of the result with one warning (class
  `baseballr_rds_incomplete`) naming the file, quoting R’s own warnings
  and, when arrow is not installed, saying how to install it; before,
  the only explanation was R’s “cannot unserialize ALTVEC” warning for
  each such column.

- [`load_ncaa_baseball_player_stats()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_player_stats.md)
  has each team’s own `team_id`, the one
  [`load_ncaa_baseball_rosters()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_rosters.md)
  uses, instead of an id that changed with every game, and new `team`
  and `player_id` columns. An opponent outside the NCAA has a name and
  no id. The files for 2012 to 2026 were republished on 2026-12-30 with
  every other column unchanged.

- **Behavior change:**
  [`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md)
  now leaves `next_avg_re` missing (`NA`) when the next base-out (or
  count-base-out) state has no row in the run-expectancy table, instead
  of scoring it 0, so `change_re` and `re24` are `NA` for that event
  too. An event with no next state in its half-inning still scores 0.
  The table is built from the innings before the 9th, so a state first
  reached in the 9th was scored as if the inning had ended. This is
  sportsdataverse-py’s convention too: its `run_value()` returns NaN for
  a state its matrix has no row for (its matrix is built differently, so
  the two can call different states unseen).
  [`linear_weights_savant()`](https://billpetti.github.io/baseballr/reference/linear_weights_savant.md)
  leaves those events out of its means. The
  [`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md)
  and
  [`linear_weights_savant()`](https://billpetti.github.io/baseballr/reference/linear_weights_savant.md)
  examples now pass `level = "plate appearance"`; the plural they used
  ran the pitch level.

- [`ggspraychart()`](https://billpetti.github.io/baseballr/reference/ggspraychart.md)
  and
  [`statline_from_statcast()`](https://billpetti.github.io/baseballr/reference/statline_from_statcast.md)
  no longer raise deprecation warnings.
  [`ggspraychart()`](https://billpetti.github.io/baseballr/reference/ggspraychart.md)
  used
  [`aes_string()`](https://ggplot2.tidyverse.org/reference/aes_.html)
  (deprecated in ggplot2 3.0.0) and, for density plots, `..level..` and
  `guide = FALSE`;
  [`statline_from_statcast()`](https://billpetti.github.io/baseballr/reference/statline_from_statcast.md)
  used `.data$` inside
  [`vars()`](https://dplyr.tidyverse.org/reference/vars.html)
  (deprecated in tidyselect 1.2.0). The `.data$` column names passed to
  [`tidyr::spread()`](https://tidyr.tidyverse.org/reference/spread.html)
  and [`dplyr::pull()`](https://dplyr.tidyverse.org/reference/pull.html)
  in
  [`statline_from_statcast()`](https://billpetti.github.io/baseballr/reference/statline_from_statcast.md),
  [`mlb_game_info()`](https://billpetti.github.io/baseballr/reference/mlb_game_info.md)
  and
  [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md)
  are now strings too.

- `stats` moves from `Suggests` to `Imports`
  ([\#424](https://github.com/billpetti/baseballr/issues/424),
  [@MichaelChirico](https://github.com/billpetti/MichaelChirico)). The
  package imports from it in `NAMESPACE`, which R-devel reports as “Base
  package in Suggests/Enhances imported in NAMESPACE”; this clears that
  NOTE on the CRAN r-devel check flavours.

- A warning while parsing no longer throws away the result. The ESPN
  wrappers,
  [`bref_daily_batter()`](https://billpetti.github.io/baseballr/reference/bref_daily_batter.md)
  and
  [`fg_projections()`](https://billpetti.github.io/baseballr/reference/fg_projections.md)
  caught warnings with `tryCatch(warning = )`, which unwinds the call,
  so a harmless warning (e.g.
  [`data.frame()`](https://rdrr.io/r/base/data.frame.html)’s “row names
  were found from a short variable”) made them return an empty frame;
  [`espn_mlb_team_current_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_current_roster.md)
  returned 0 rows for every team. Those 124 calls now raise the warning
  and carry on (see “Warnings and errors now name their source” below).

- [`espn_mlb_game_team_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_team_roster.md)
  /
  [`espn_college_baseball_game_team_roster()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_team_roster.md)
  read the lineup again: ESPN moved it from `items` to `entries` +
  `pitchers`. Rows now carry `role`, `display_name`, `bat_order`,
  `starter`, `position_id` and substitution flags alongside the existing
  columns.

- [`espn_mlb_team_leaders()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_leaders.md)
  /
  [`espn_college_baseball_team_leaders()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_leaders.md)
  return leaders again (ESPN’s site-v2 leaders route now answers with an
  empty body): they read the core API, which also honours `season`, and
  add `category_abbr` and `display_value`.

- [`espn_mlb_team_injuries()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_injuries.md)
  returns injuries again. ESPN’s site route answers an empty object or
  HTTP 500 for every team, so it reads the core API
  (`sports.core.api.espn.com/.../teams/{team_id}/injuries`) and follows
  each injury’s and athlete’s `$ref`. Column changes: `type`, `side` and
  `returns_at` are now filled (body part, side, expected return date;
  they were always `NA`), `date` is the report’s ISO 8601 timestamp, and
  `injury_id` and `detail` (e.g. “Surgery”, “Strain”) are new. A team
  with no injuries gives a zero-row frame with the same columns.

- [`espn_mlb_injuries()`](https://billpetti.github.io/baseballr/reference/espn_mlb_injuries.md)
  returns one row per injury again. ESPN groups the league-wide response
  by team, with each team’s injuries one level down, and the parser read
  each team as one injury, so it returned one all-`NA` row per team. It
  now reads every team’s injuries, with the same columns as
  [`espn_mlb_team_injuries()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_injuries.md)
  plus `season`; `athlete_id` comes from the player’s ESPN links, since
  the athlete object carries no id.

- [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  stops with an error naming the cause instead of returning nothing
  ([\#442](https://github.com/billpetti/baseballr/issues/442)).
  stats.ncaa.org now sends its data pages to a Terms and Conditions page
  (`/stats_terms`) that a visitor must agree to. baseballr does not
  accept those terms on anyone’s behalf, so every stats.ncaa.org request
  that lands on that page raises a `baseballr_ncaa_terms_error`.
  [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  passes that error on; the other NCAA scrapers print it as a message,
  as they do any request error. The season-team id lookup behind
  [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  no longer returns `NA` for an unknown season, an HTTP error, a
  bot-challenge page or a roster page without a Team Statistics link: it
  raises a `baseballr_error` naming which, so no url is built from a
  missing id.

- [`espn_mlb_conferences()`](https://billpetti.github.io/baseballr/reference/espn_mlb_conferences.md)
  /
  [`espn_college_baseball_conferences()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_conferences.md)
  return the documented empty frame instead of erroring when ESPN sends
  no conferences.

- [`espn_mlb_betting()`](https://billpetti.github.io/baseballr/reference/espn_mlb_betting.md)
  keeps the against-the-spread table for a completed game. ESPN sends an
  empty `pickcenter` once a game is over, and parsing it raised an error
  that emptied all three tables.

- ESPN player functions, with their college baseball twins, return
  values where they returned blank columns. ESPN nests these responses,
  and the parsers read only their outer level:

  - [`espn_mlb_player_gamelog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_gamelog.md)
    adds each game’s `season_type_name` and one column per statistic.
  - [`espn_mlb_player_splits()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_splits.md)
    returns one row per split with its statistics as columns
    (`category`, `split_name`, `split_abbreviation`, …). They replace
    `name`, `display_name` and `splits`, one row per split category.
  - [`espn_mlb_player_overview()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_overview.md)
    fills `Statistics`, `Last5Games` and `FantasyOutlook`, which were
    always empty.
  - [`espn_mlb_player_stats_v3()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_stats_v3.md)
    names every statistic and returns it as a number. The columns
    replace `stats`, an unnamed list.
  - [`espn_mlb_player_statisticslog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_statisticslog.md)
    returns one row per season, season type and total or team, with a
    link to the statistics (`statistics_ref`). `statistics`, which held
    no values, is gone.
  - [`espn_mlb_player_eventlog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_eventlog.md)
    and
    [`espn_mlb_player_eventlog_v2()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_eventlog_v2.md)
    return the whole season. They stopped at ESPN’s first page of 25
    games.
  - [`espn_mlb_player_awards()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_awards.md)
    names each award and lists all of them, not the first 25. ESPN sends
    links only, so it makes one more request for each different award.

- [`espn_mlb_team_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_roster.md)
  returns every player of the team’s current roster. It returned a blank
  row instead.

- [`espn_mlb_team_schedule()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_schedule.md)
  fills the opponent, scores, result, broadcast and season type,
  [`espn_mlb_game_odds()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_odds.md)
  the opening and closing money lines,
  [`espn_mlb_game_probabilities()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_probabilities.md)
  `play_id`,
  [`espn_mlb_game_officials()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_officials.md)
  `full_name` and
  [`espn_mlb_game_broadcasts()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_broadcasts.md)
  `names`.

- [`edge_code()`](https://billpetti.github.io/baseballr/reference/edge_code.md)
  accepts Statcast data: `plate_x` / `plate_z` / `description` are used
  when the PITCHf/x `px` / `pz` / `des2` columns are absent, and pitch
  descriptions are matched case-insensitively.

- The
  [`espn_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_pbp.md),
  [`espn_mlb_team_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_box.md),
  [`espn_mlb_player_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_box.md)
  and
  [`espn_mlb_game_rosters()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_rosters.md)
  examples use a game ESPN still serves.

- [`statcast_search_minors()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  returns minor-league games again
  ([\#432](https://github.com/billpetti/baseballr/issues/432)). Baseball
  Savant’s `statcast-search-minors` route serves the MLB search unless
  the query also carries `minors=true`, so the function was returning
  MLB pitches.

- [`mlb_standings()`](https://billpetti.github.io/baseballr/reference/mlb_standings.md)
  accepts a vector `league_id`, as documented (`league_id = c(103, 104)`
  for both leagues):
  [`httr2::url_modify_query()`](https://httr2.r-lib.org/reference/url_modify.html)
  refused it (“All vector elements of `...` must be length 1”), so the
  call failed before reaching the API. The ids are now comma-joined,
  which the MLB Stats API reads.

- `httr2 (>= 1.1.0)`:
  [`httr2::url_modify_query()`](https://httr2.r-lib.org/reference/url_modify.html),
  which the MLB Stats API wrappers build every request with, first
  appeared in httr2 1.1.0.

- [`tail()`](https://rdrr.io/r/utils/head.html) works on the result of
  every loader,
  [`chadwick_player_lu()`](https://billpetti.github.io/baseballr/reference/chadwick_player_lu.md),
  and every function that returns a `baseballr_data` tibble. The class
  vector they set, in the `load_ncaa_baseball_*()` loaders,
  [`chadwick_player_lu()`](https://billpetti.github.io/baseballr/reference/chadwick_player_lu.md)
  and `make_baseballr_data()`, still listed `data.table`, so
  [`tail()`](https://rdrr.io/r/utils/head.html) failed with “Can’t
  subset columns past the end” (the bug fixed in hoopR as
  [hoopR#88](https://github.com/sportsdataverse/hoopR/issues/88)). The
  class is now `baseballr_data` / `tbl_df` / `tbl` / `data.frame`, so
  these results no longer inherit from `data.table` (they never carried
  a valid `data.table` self-reference): code that tests
  `inherits(x, "data.table")` on them now gets `FALSE`. Convert with
  [`data.table::as.data.table()`](https://rdrr.io/pkg/data.table/man/as.data.table.html)
  if you need one.

- A slow release download no longer drops a season from a multi-season
  load. The `.rds` and group `.csv` reads behind every release-backed
  `load_*()` loader raise the download timeout to at least 150 seconds
  (a larger `options(timeout)` is kept, and the option is restored
  afterwards) and retry a failed download twice. A 404 is not retried.
  If a file still fails, the warning names its URL and says the result
  is incomplete; the seasons that loaded are still returned.

- [`chadwick_player_lu()`](https://billpetti.github.io/baseballr/reference/chadwick_player_lu.md)
  (and
  [`playerid_lookup()`](https://billpetti.github.io/baseballr/reference/chadwick_player_id_lu.md)
  /
  [`playername_lookup()`](https://billpetti.github.io/baseballr/reference/chadwick_player_name_lu.md),
  which call it) retries the Chadwick register downloads the same way,
  so one slow `people-*.csv` no longer fails the whole lookup. A file
  that still fails is named in a warning and left out of the result; if
  no file downloads, it raises an error.

- [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  (and
  [`statcast_search_batters()`](https://billpetti.github.io/baseballr/reference/statcast_search.md),
  [`statcast_search_pitchers()`](https://billpetti.github.io/baseballr/reference/statcast_search.md),
  [`statcast_search_minors()`](https://billpetti.github.io/baseballr/reference/statcast_search.md),
  [`statcast_search_wbc()`](https://billpetti.github.io/baseballr/reference/statcast_search.md),
  [`scrape_statcast_savant()`](https://billpetti.github.io/baseballr/reference/scrape_statcast_savant.md))
  returns a one-row result, such as a single-pitch query, instead of
  warning “No valid data found” and returning it unprocessed. An empty
  export still gives that warning.

- An HTTP error is reported as one instead of being read as data. The
  MLB Stats API and FanGraphs request helpers parsed the body of a 401,
  404 or 500 answer as if it were the result, so a wrapper returned the
  error body’s fields or failed on a missing column with no mention of
  the status. They, and the status check the ESPN and NCAA wrappers use,
  now raise a `baseballr_http_error` naming the status, the host and
  path and the error body’s message, which the wrapper reports as its
  cause.
  [`espn_mlb_wp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_wp.md)
  and
  [`ncaa_teams()`](https://billpetti.github.io/baseballr/reference/ncaa_teams.md)
  now check the status too.

### Warnings and errors now name their source

- Each warning raised while a wrapper parses is passed on as a
  `baseballr_warning` that names the function, for example
  `espn_mlb_teams(): NAs introduced by coercion`, and the function still
  returns its data. 29 of the 124 wrappers above dropped the warning
  with no message, and the other 95 printed a generic “Warning
  retrieving …” alert. Quiet them with
  `suppressWarnings(classes = "baseballr_warning")`; the warning keeps
  any custom class it had, so an existing `classes =` filter still
  matches.
- Warnings and errors from the shared ESPN helpers name the function you
  called.
  [`espn_mlb_player_seasons()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_seasons.md)
  and
  [`espn_college_baseball_player_seasons()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_seasons.md)
  both run one internal helper, whose warnings read
  `.espn_baseball_athlete_seasons(): ...` and whose error messages named
  no function; they now read `espn_mlb_player_seasons(): ...` (or the
  college twin), also when the function is called through
  [`lapply()`](https://rdrr.io/r/base/lapply.html) or
  [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html).
- Error messages now carry the cause. 107 error handlers (in most of the
  `mlb_*()` and `fg_*()` wrappers, both `sptrc_*()` wrappers,
  [`load_game_info_sup()`](https://billpetti.github.io/baseballr/reference/load_game_info_sup.md),
  [`ncaa_roster()`](https://billpetti.github.io/baseballr/reference/ncaa_roster.md),
  [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md)
  and
  [`ncaa_teams()`](https://billpetti.github.io/baseballr/reference/ncaa_teams.md))
  printed only “Invalid arguments provided” or “Invalid arguments or no
  … data available!”, so an HTTP 429, a 403 and a parse failure all read
  like an empty result; they now add the underlying error. Seven ESPN
  requests whose failure was dropped silently (a season type, a prop-bet
  page, a leader’s name lookup) now say which URL failed and why.
- [`ncaa_pbp()`](https://billpetti.github.io/baseballr/reference/ncaa_pbp.md),
  [`ncaa_roster()`](https://billpetti.github.io/baseballr/reference/ncaa_roster.md)
  and
  [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md)
  return `NULL` with that message when the request fails, instead of
  erroring with “object ‘mapped_table’ not found” (or `roster` /
  `sched`).
- [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  passes on a warning from reading Savant’s CSV (a truncated or
  misaligned export) instead of suppressing it, and its error says why
  no payload came back.
- [`statcast_search.default()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  falls back to today when `end_date` cannot be read as a date, as its
  message always said.
  [`as.Date()`](https://rdrr.io/pkg/zoo/man/as.Date.html) errors rather
  than warns on such input, so the fallback never ran and the error
  escaped.
- [`chadwick_path()`](https://billpetti.github.io/baseballr/reference/chadwick_path.md)
  finds `cwevent` with
  [`Sys.which()`](https://rdrr.io/r/base/Sys.which.html) and no longer
  errors when `where` (Windows) lists more than one match.

### Dependencies

- `httr2 (>= 1.2.0)`, for parallel requests to ESPN.
- `Rcpp` and `RcppParallel` are no longer imported. baseballr has no
  compiled code and used neither; `RcppParallel` pulled in TBB on source
  installs.
- `furrr`, `ggrepel`, `RSQLite`, `stringi` and `usethis` leave
  `Suggests`: nothing in the package, its tests or its articles uses
  them.
- `arrow` joins `Suggests`, so a release `.rds` written with arrow
  vectors can still be read, and the release loaders’ warning names it
  ([\#457](https://github.com/billpetti/baseballr/issues/457)).
- `testthat (>= 3.1.7)` in `Suggests`: the tests use
  `local_mocked_bindings()`.

### Documentation

- The
  [`fg_team_batter()`](https://billpetti.github.io/baseballr/reference/fg_team_batter.md)
  and
  [`fg_team_pitcher()`](https://billpetti.github.io/baseballr/reference/fg_team_pitcher.md)
  return tables no longer list `rFTeamV`, `rBTeamV` and `rTV`
  ([\#434](https://github.com/billpetti/baseballr/issues/434)):
  FanGraphs’ team leaderboards stopped returning them. The player
  leaderboards
  ([`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md),
  [`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md))
  still return them and are unchanged.
- ESPN examples use ids ESPN still serves. The MLB game examples use the
  2024 World Series Game 5 (`401701044`), the player examples Aaron
  Judge (`33192`), the coach examples Dave Roberts (`154`), and the
  college examples a current athlete, the Division I group (`26`) and
  the D1Baseball ranking (`10543`); they had used a 2021 game, a player
  retired since 1998 and ids ESPN dropped.
- 47 ESPN functions, and
  [`mlb_player_game_stats_current()`](https://billpetti.github.io/baseballr/reference/mlb_player_game_stats_current.md),
  now carry an “Endpoint status” section: their route answers an error
  or nothing for every id tried (for example MLB draft, power index,
  tournaments and rankings, and the college coach, player statistics and
  game officials routes). They still return the documented empty frame;
  [`mlb_player_game_stats_current()`](https://billpetti.github.io/baseballr/reference/mlb_player_game_stats_current.md)
  returns `NULL`.
- 103 blank column descriptions on the ESPN help pages are filled in,
  and the player pages say what does not follow `season`: a roster is
  always the current one, and the player overview is as of today.
- The `load_mlb_*()` model loaders’ return value now gives each
  dataset’s row grain (for example
  [`load_mlb_wpa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
  is one row per plate appearance and
  [`load_mlb_oaa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
  one row per fielder, position and season); it had said every dataset
  was one row per player-season or game-state cell.
- [`load_ncaa_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_pbp.md)
  documents its first season as 2012 (it had documented 2022) and
  [`load_ncaa_baseball_schedule()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_schedule.md)
  as 2011, the first ones published, and `seasons = TRUE` starts there.
  The schedule loader had refused
  2011. Nearly every `contest_id` is missing in the 2011 schedule and
        about 60% are in 2012, so those games cannot all be joined to
        play-by-play.
- Help pages and the contributor instructions no longer name functions
  that do not exist: the
  [`?metrics`](https://billpetti.github.io/baseballr/reference/metrics.md)
  example calls
  [`fip_plus()`](https://billpetti.github.io/baseballr/reference/fip_plus.md)
  (it said `fips_plus()`),
  [`?mlb_stats_endpoints`](https://billpetti.github.io/baseballr/reference/mlb_stats_endpoints.md)
  drops `mlb_stats_streaks()` (never exported),
  [`espn_mlb_game_play()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_play.md)
  and
  [`espn_college_baseball_game_play()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_play.md)
  point at
  [`espn_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_pbp.md)
  /
  [`espn_college_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_pbp.md)
  for play ids, and
  [`espn_mlb_season_ranking()`](https://billpetti.github.io/baseballr/reference/espn_mlb_season_ranking.md)
  links
  [`espn_mlb_week_ranking()`](https://billpetti.github.io/baseballr/reference/espn_mlb_week_ranking.md)
  for the ranked teams instead of calling it forthcoming. Source
  comments on the internal ESPN calendar and news helpers name the MLB
  and college baseball wrappers they back instead of `espn_mbb_*()`.

### Tests

- Offline tests for the ESPN MLB / college baseball, MLB Stats API and
  Fox wrappers replay responses recorded from those sources
  (`tests/testthat/fixtures/http/`, re-recorded with
  `data-raw/http_fixtures/record_fixtures.R`), so they run on CI without
  network access. Offline tests for the Statcast-based helpers
  ([`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md),
  `run_expectancy_table()`,
  [`linear_weights_savant()`](https://billpetti.github.io/baseballr/reference/linear_weights_savant.md),
  [`statline_from_statcast()`](https://billpetti.github.io/baseballr/reference/statline_from_statcast.md),
  [`edge_code()`](https://billpetti.github.io/baseballr/reference/edge_code.md),
  [`ggspraychart()`](https://billpetti.github.io/baseballr/reference/ggspraychart.md))
  use one recorded game.

## baseballr 2.0.0

CRAN release: 2026-08-26

#### New features

- [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  no longer renames Savant CSV columns by position. Savant’s own header
  row is trusted as-is (its names are already the canonical
  identifiers), so a column inserted mid-export can never again silently
  shift every downstream value — the “`n_thruorder_pitcher` showing
  `AGE`” failure class
  ([\#337](https://github.com/billpetti/baseballr/issues/337),
  [\#354](https://github.com/billpetti/baseballr/issues/354),
  [\#371](https://github.com/billpetti/baseballr/issues/371),
  [\#390](https://github.com/billpetti/baseballr/issues/390),
  [\#408](https://github.com/billpetti/baseballr/issues/408),
  [\#416](https://github.com/billpetti/baseballr/issues/416)). Genuinely
  new Savant columns now arrive under their own names with an
  informational message.
- [`statcast_search_minors()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  and
  [`statcast_search_wbc()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  — the minor-league and World Baseball Classic Statcast searches
  (separate Savant routes, same columns)
  ([\#339](https://github.com/billpetti/baseballr/issues/339),
  [\#395](https://github.com/billpetti/baseballr/issues/395)).
- [`statcast_pitch_colors()`](https://billpetti.github.io/baseballr/reference/statcast_pitch_colors.md)
  — Baseball Savant’s pitch-type color palette as a tibble for
  consistent pitch charts
  ([\#356](https://github.com/billpetti/baseballr/issues/356)).
- Eleven `load_mlb_*()` loaders for the pre-computed MLB model datasets
  on the sportsdataverse-data releases (expected stats/HR, batter
  projections, Stuff+/Command+/xERA, OAA, catcher framing, RE24 matrix,
  WE table, WPA), mirroring sportsdataverse-py’s loader surface.
- [`mlb_stats()`](https://billpetti.github.io/baseballr/reference/mlb_stats.md)
  and
  [`mlb_teams_stats()`](https://billpetti.github.io/baseballr/reference/mlb_teams_stats.md)
  gain `sit_codes` for situational splits via `stat_type = "statSplits"`
  (vs L/R, home/away, RISP, …)
  ([\#278](https://github.com/billpetti/baseballr/issues/278),
  [\#304](https://github.com/billpetti/baseballr/issues/304),
  [\#383](https://github.com/billpetti/baseballr/issues/383)). Note the
  upstream leaders endpoints ignore `sitCodes`.
- [`fg_projections()`](https://billpetti.github.io/baseballr/reference/fg_projections.md)
  — FanGraphs player projections (Steamer, ZiPS, ATC, THE BAT and
  rest-of-season variants; batting and pitching)
  ([\#182](https://github.com/billpetti/baseballr/issues/182)).
- [`ggpitchzone()`](https://billpetti.github.io/baseballr/reference/ggpitchzone.md)
  — pitch-location plot from the catcher’s perspective with the strike
  zone overlaid, colored with the Savant pitch-type palette
  ([\#260](https://github.com/billpetti/baseballr/issues/260)).

#### Bug fixes

- [`mlb_pbp()`](https://billpetti.github.io/baseballr/reference/mlb_pbp.md)
  no longer back-fills the at-bat-level `matchup.postOn*` /
  `matchup.splits.menOnBase` columns across at-bat and half-inning
  boundaries — bases-empty plays previously inherited baserunner ids
  from the next at-bat
  ([\#263](https://github.com/billpetti/baseballr/issues/263)). This
  corrects long-standing output.

- [`mlb_pbp()`](https://billpetti.github.io/baseballr/reference/mlb_pbp.md)’s
  `count.balls.start` / `count.strikes.start` are now true pre-pitch
  counts (the previous event’s post-pitch count within the at-bat, 0-0
  before the first pitch). They previously carried the post-pitch counts
  under a pre-pitch name
  ([\#131](https://github.com/billpetti/baseballr/issues/131),
  [\#252](https://github.com/billpetti/baseballr/issues/252)).

- [`mlb_game_info()`](https://billpetti.github.io/baseballr/reference/mlb_game_info.md)
  degrades gracefully for games that have not started:
  venue/weather/status return with `NA` attendance and first-pitch
  fields instead of erroring
  ([\#363](https://github.com/billpetti/baseballr/issues/363)).

- [`mlb_pbp()`](https://billpetti.github.io/baseballr/reference/mlb_pbp.md)
  works for pre-2010 games again: play events are tied to their at-bat
  by position instead of an `endTime` join the older feeds don’t carry
  ([\#233](https://github.com/billpetti/baseballr/issues/233)).
  Modern-game output is unchanged.

- `mlb_pbp(add_base_state = TRUE)` appends per-event pre-pitch
  base-occupancy columns (`pre_on_1b` / `pre_on_2b` / `pre_on_3b`,
  runner MLBAM ids) reconstructed from the feed’s runner-movement
  records, including the extra-innings automatic runner. Validated
  pitch-for-pitch against Statcast’s own `on_1b/2b/3b` columns:
  4,388/4,388 states agree across a full 15-game slate
  ([\#276](https://github.com/billpetti/baseballr/issues/276)).

- [`bref_standings_on_date()`](https://billpetti.github.io/baseballr/reference/bref_standings_on_date.md)
  supports every divisional era: pre-1969 league-only standings,
  1969-1993 East/West, and 1994+ East/Central/West. Tables are named
  from the page’s own section headings, and requesting a division that
  did not exist for the date errors with the era’s available options
  ([\#253](https://github.com/billpetti/baseballr/issues/253)).

- [`mlb_rosters()`](https://billpetti.github.io/baseballr/reference/mlb_rosters.md)
  documents the
  [`mlb_teams()`](https://billpetti.github.io/baseballr/reference/mlb_teams.md)
  team-id lookup
  ([\#376](https://github.com/billpetti/baseballr/issues/376)).

- Added read-only **Fox Sports “Bifrost”** MLB wrappers (`fox_mlb_*()`)
  over `api.foxsports.com/bifrost/v1/mlb/*`:
  [`fox_mlb_team_roster()`](https://billpetti.github.io/baseballr/reference/fox_mlb_team_roster.md),
  [`fox_mlb_team_stats()`](https://billpetti.github.io/baseballr/reference/fox_mlb_team_stats.md),
  [`fox_mlb_team_gamelog()`](https://billpetti.github.io/baseballr/reference/fox_mlb_team_gamelog.md),
  [`fox_mlb_standings()`](https://billpetti.github.io/baseballr/reference/fox_mlb_standings.md),
  [`fox_mlb_league_leaders()`](https://billpetti.github.io/baseballr/reference/fox_mlb_league_leaders.md),
  and
  [`fox_mlb_odds()`](https://billpetti.github.io/baseballr/reference/fox_mlb_odds.md).
  They flatten Fox’s layout-oriented JSON (sections → tables → rows →
  cells) into tidy `baseballr_data` tibbles. Fox does not expose MLB
  play-by-play or boxscore via `event/{id}/data`, so those are
  intentionally omitted. Parallels the cfbfastR / hoopR / fastRhockey /
  sportsdataverse-py `fox_*` families.

- Added a full **ESPN MLB** wrapper family (`espn_mlb_*()`, 100+
  functions) mirroring the naming and structure of the sister
  SportsDataverse packages (hoopR `espn_nba_*`/`espn_mbb_*`, wehoop
  `espn_wnba_*`/`espn_wbb_*`, cfbfastR `espn_cfb_*`). It covers ESPN’s
  three public hosts:

  - **Game data** (`site.api.espn.com`):
    [`espn_mlb_scoreboard()`](https://billpetti.github.io/baseballr/reference/espn_mlb_scoreboard.md),
    [`espn_mlb_pbp()`](https://billpetti.github.io/baseballr/reference/espn_mlb_pbp.md)
    (pitch/at-bat level),
    [`espn_mlb_team_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_box.md),
    [`espn_mlb_player_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_box.md),
    [`espn_mlb_game_all()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_all.md),
    [`espn_mlb_game_rosters()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_rosters.md),
    [`espn_mlb_teams()`](https://billpetti.github.io/baseballr/reference/espn_mlb_teams.md),
    [`espn_mlb_team_current_roster()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_current_roster.md),
    [`espn_mlb_standings()`](https://billpetti.github.io/baseballr/reference/espn_mlb_standings.md),
    [`espn_mlb_betting()`](https://billpetti.github.io/baseballr/reference/espn_mlb_betting.md).
    Baseball-specific extractors with no basketball analogue:
    [`espn_mlb_game_probables()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_probables.md)
    (probable / announced starting pitchers) and
    [`espn_mlb_game_info()`](https://billpetti.github.io/baseballr/reference/espn_mlb_game_info.md)
    (venue, attendance, game duration, and the umpire crew).
  - **Reference data** (`sports.core.api.espn.com`): athletes, coaches,
    seasons, franchises, draft, futures, leaders, positions, powerindex,
    events, plays, per-competitor game detail, and the `season_*`
    family.
  - **Athlete data** (`site.web.api.espn.com`):
    [`espn_mlb_player_overview()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_overview.md),
    [`espn_mlb_player_gamelog()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_gamelog.md),
    [`espn_mlb_player_splits()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_splits.md),
    [`espn_mlb_player_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_stats.md),
    [`espn_mlb_team_stats()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_stats.md).
    Box scores are returned as wide, clean-named `baseballr_data`
    tibbles (one row per team for
    [`espn_mlb_team_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_team_box.md);
    one row per athlete-side, tagged `stat_group`, for
    [`espn_mlb_player_box()`](https://billpetti.github.io/baseballr/reference/espn_mlb_player_box.md)),
    with the baseball `batting`/`pitching`/`fielding` stat groups parsed
    natively. ESPN requests share an internal `httr2` layer
    ([`.retry_request()`](https://billpetti.github.io/baseballr/reference/dot-retry_request.md))
    that honours `options(baseballr.proxy = ...)`. Live tests are gated
    behind `ESPN_MLB_TESTS=1` (`skip_espn_test()`).

- Added a full **ESPN College Baseball** wrapper family
  (`espn_college_baseball_*()`, 70 functions) covering ESPN’s NCAA
  college-baseball endpoints (sport `baseball`, league
  `college-baseball`). They are thin twins of the `espn_mlb_*()` family
  over the same league-parameterized helpers, so return shapes match
  their MLB counterparts. Coverage includes game data
  ([`espn_college_baseball_scoreboard()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_scoreboard.md),
  [`espn_college_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_pbp.md),
  [`espn_college_baseball_team_box()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_team_box.md),
  [`espn_college_baseball_player_box()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_player_box.md),
  [`espn_college_baseball_game_all()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_all.md),
  [`espn_college_baseball_game_rosters()`](https://billpetti.github.io/baseballr/reference/espn_college_baseball_game_rosters.md)),
  teams / standings / rankings / news / conferences, the team-detail and
  athlete families, the core-v2 reference graph (seasons, season types,
  groups, venues, coaches, calendar), per-competitor game sub-resources,
  and tournaments (the College World Series is an ESPN tournament).
  Endpoints ESPN does not serve for college baseball (injuries,
  win-probability, betting futures/odds, athlete contracts,
  transactions, draft, depth charts) are intentionally omitted. A new
  helper
  [`most_recent_college_baseball_season()`](https://billpetti.github.io/baseballr/reference/most_recent_college_baseball_season.md)
  supplies the season default.

#### Bug fixes

- [`bref_standings_on_date()`](https://billpetti.github.io/baseballr/reference/bref_standings_on_date.md),
  [`bref_daily_batter()`](https://billpetti.github.io/baseballr/reference/bref_daily_batter.md),
  [`bref_daily_pitcher()`](https://billpetti.github.io/baseballr/reference/bref_daily_pitcher.md),
  and
  [`bref_team_results()`](https://billpetti.github.io/baseballr/reference/bref_team_results.md)
  now retry on HTTP 429 (Too Many Requests) from Baseball Reference with
  exponential backoff (up to 3 tries) via a new
  [`bref_read_html()`](https://billpetti.github.io/baseballr/reference/bref_read_html.md)
  helper that wraps
  [`httr2::req_retry()`](https://httr2.r-lib.org/reference/req_retry.html).
  Previously, a 429 was swallowed by the `tryCatch` into a misleading
  “Invalid arguments or no data available” message, leaving the returned
  data as `NULL`
  ([\#344](https://github.com/billpetti/baseballr/issues/344)). Error
  handlers also now print the original error message for diagnosis.
- The NCAA family
  ([`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md),
  [`ncaa_roster()`](https://billpetti.github.io/baseballr/reference/ncaa_roster.md),
  [`ncaa_teams()`](https://billpetti.github.io/baseballr/reference/ncaa_teams.md),
  [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md),
  [`ncaa_pbp()`](https://billpetti.github.io/baseballr/reference/ncaa_pbp.md),
  [`ncaa_game_logs()`](https://billpetti.github.io/baseballr/reference/ncaa_game_logs.md),
  [`ncaa_lineups()`](https://billpetti.github.io/baseballr/reference/ncaa_lineups.md),
  [`ncaa_park_factor()`](https://billpetti.github.io/baseballr/reference/ncaa_park_factor.md))
  can fetch `stats.ncaa.org` again — clearing the new Akamai 403 / soft
  `bm-verify` block — after the site simultaneously (a) tightened its
  Akamai bot protection and (b) redesigned its pages
  ([\#410](https://github.com/billpetti/baseballr/issues/410)). Each
  affected scraper was also updated for the new page layout (details
  below); clearing the block needs the optional `chromote` + Google
  Chrome browser fallback.
  - **Akamai bypass.** `stats.ncaa.org` now blocks every `httr2`/`curl`
    request — a hard 403 or a soft HTTP-200 `bm-verify` interstitial —
    on the client’s TLS/sensor fingerprint, so no header set can clear
    it, and a *vanilla* headless Chrome is blocked too (Akamai
    fingerprints the `HeadlessChrome` user-agent and the
    `navigator.webdriver` flag).
    [`request_with_proxy()`](https://billpetti.github.io/baseballr/reference/request_with_proxy.md)
    now falls back to a **stealth headless-Chrome** fetch (real Chrome
    user-agent, `navigator.webdriver` hidden) via the optional
    `chromote` package, wrapping the rendered HTML in a synthetic
    response so every caller is unaffected. The browser session is
    cached and reused. `chromote` + Google Chrome are an optional
    (`Suggests`) dependency; when absent the scrapers emit a clear
    install message. The fast `httr2` path is used whenever Akamai
    allows it and resumes automatically if the edge relaxes.
  - **Page-redesign parsers.** Each scraper was updated for the new
    layout:
    [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md)
    selects the schedule table by its header columns (it moved out of
    `<fieldset>` into a plain `<table>`);
    [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
    reads the migrated `/teams/{season_team_id}/season_to_date_stats`
    `#stat_grid`;
    [`ncaa_pbp()`](https://billpetti.github.io/baseballr/reference/ncaa_pbp.md)
    follows the “Play By Play” tab and parses the `table.table` inning
    tables;
    [`ncaa_game_logs()`](https://billpetti.github.io/baseballr/reference/ncaa_game_logs.md)
    reads the `/players/{id}` `#game_log` / `#career_totals` grids; and
    [`ncaa_lineups()`](https://billpetti.github.io/baseballr/reference/ncaa_lineups.md)
    derives the batting order from the `individual_stats` box scores.
- [`ncaa_game_logs()`](https://billpetti.github.io/baseballr/reference/ncaa_game_logs.md)
  and
  [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  gain **`type = "fielding"`** support (previously only `"batting"` /
  `"pitching"`).
- `edge_frequency(df, group = ...)` now groups by the column named in
  the `group` argument. It previously grouped by a literal column named
  `group` (`.data$group`), so passing a `group` (e.g. `"pitcher"`)
  errored unless the data happened to have a `group` column and
  otherwise ignored the argument.
- [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  now assigns Baseball Savant’s columns length-tolerantly and recognizes
  the newest Savant column definitions, so columns added to (or
  reordered in) the CSV export no longer break the function with a
  “can’t assign N names to an M column data.table” error
  ([\#337](https://github.com/billpetti/baseballr/issues/337),
  [\#354](https://github.com/billpetti/baseballr/issues/354),
  [\#371](https://github.com/billpetti/baseballr/issues/371),
  [\#390](https://github.com/billpetti/baseballr/issues/390)).
- [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  now recognizes Baseball Savant’s `miss_distance` column (the
  bat-tracking swing-and-miss distance). Savant inserted it *mid-frame*
  — between `swing_length` and `estimated_slg_using_speedangle`, not as
  a trailing column — so the length-tolerant positional rename labeled
  it (and every column after it) one position off: `miss_distance`
  dropped out and the trailing bat-tracking columns were silently
  mislabeled. `miss_distance` is now in the canonical column list at its
  real position, so it comes through under its own name and the columns
  after it line up again
  ([\#408](https://github.com/billpetti/baseballr/issues/408)).
- [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  (via
  [`process_statcast_payload()`](https://billpetti.github.io/baseballr/reference/process_statcast_payload.md))
  now normalizes blank character fields to `NA`. Baseball Savant exports
  empty fields as empty strings, so character columns such as `events`,
  `des`, and `description` were coming back as `""` rather than `NA`
  (numeric columns were unaffected). This broke downstream helpers that
  treat missing categorical values as `NA` –
  e.g. `metrics_linear_weights_savant()` was not folding balls/strikes
  into the `events` column
  ([\#275](https://github.com/billpetti/baseballr/issues/275)).
- [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
  (via
  [`process_statcast_payload()`](https://billpetti.github.io/baseballr/reference/process_statcast_payload.md))
  returns data again. Baseball Savant’s CSV export ships the `pitcher`
  and `fielder_2` columns twice (the trailing repeats carry identical
  values), and after the positional header rename those duplicate names
  survived into the payload.
  [`dplyr::across()`](https://dplyr.tidyverse.org/reference/across.html)/[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
  reject a frame with duplicate names
  (`Can't transform a data frame with duplicate names`), so the function
  now drops the duplicate-named columns (keeping the first occurrence)
  before any column-wise transform, class-aware for the `data.table`
  payload returned by
  [`csv_from_url()`](https://billpetti.github.io/baseballr/reference/csv_from_url.md).
- [`sptrc_team_active_payroll()`](https://billpetti.github.io/baseballr/reference/sptrc_team_active_payroll.md)
  and
  [`sptrc_league_payrolls()`](https://billpetti.github.io/baseballr/reference/sptrc_league_payrolls.md)
  updated for Spotrac’s new `/payroll/_/year/<year>/` URLs and changed
  table schema; parsing is now resilient to column-order changes and
  both functions return data again
  ([\#392](https://github.com/billpetti/baseballr/issues/392)).
- Wrappers that build their result inside
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html) now initialize
  the return value first, so an API error returns an empty value with a
  `cli` message instead of an `object '<var>' not found` error.
- [`mlb_game_timecodes()`](https://billpetti.github.io/baseballr/reference/mlb_game_timecodes.md)
  no longer returns `NULL`; it renamed its single column by the literal
  name `"."`, which newer R versions no longer use for the coerced
  column, so it now renames by position.
- [`mlb_homerun_derby()`](https://billpetti.github.io/baseballr/reference/mlb_homerun_derby.md)
  and
  [`mlb_homerun_derby_bracket()`](https://billpetti.github.io/baseballr/reference/mlb_homerun_derby_bracket.md)
  return data again; their column selections are now wrapped in
  [`dplyr::any_of()`](https://tidyselect.r-lib.org/reference/all_of.html)
  so the dropped `num_batters` column (no longer in the MLB Stats API
  response) no longer errors the parse.
- The NCAA functions (`ncaa_*()`) work again. `stats.ncaa.org` moved
  behind Akamai, which returns HTTP 403 “Access Denied” to requests
  lacking modern browser headers; `.ncaa_headers()` now sends the
  current client-hint / fetch-metadata headers (`sec-ch-ua`,
  `Sec-Fetch-*`, `Upgrade-Insecure-Requests`), and
  [`ncaa_teams()`](https://billpetti.github.io/baseballr/reference/ncaa_teams.md)
  /
  [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  now request over `https`.
  [`request_with_proxy()`](https://billpetti.github.io/baseballr/reference/request_with_proxy.md)
  now sleeps 5 seconds after every request (the NCAA edge aggressively
  rate-limits / IP-bans) and accepts a `proxy` argument (a URL string or
  a list of
  [`httr2::req_proxy()`](https://httr2.r-lib.org/reference/req_proxy.html)
  args, defaulting to `getOption("baseballr.proxy")`) to route and
  rotate requests through a proxy. (Verified:
  [`ncaa_roster()`](https://billpetti.github.io/baseballr/reference/ncaa_roster.md),
  [`ncaa_teams()`](https://billpetti.github.io/baseballr/reference/ncaa_teams.md).)
- [`ncaa_teams()`](https://billpetti.github.io/baseballr/reference/ncaa_teams.md)
  no longer returns `NA` ids. `stats.ncaa.org` migrated team links from
  the legacy `/team/{team_id}/{season_id}` pair to a single modern
  `/teams/{season_team_id}` resource, so the previous
  `str_extract("(\\d+)/(\\d+)")` matched nothing and
  `team_id`/`season_id` came back `NA`. The function now extracts ids
  from whichever url shape is present (legacy rows populate
  `team_id`/`season_id`; modern rows populate the new `season_team_id`
  column) so the id columns are never all-`NA` when the site flips
  formats.
- [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  builds its request correctly and fails gracefully
  ([\#379](https://github.com/billpetti/baseballr/issues/379)). The
  batting branch previously passed `id` twice and never sent
  `year_stat_category_id`, so it could not return batting stats; both
  branches now key `/team/{team_id}/stats` on the season `id` and the
  per-type stat-category id (`batting_id` / `pitching_id`) from the
  season-id lookup. The stats endpoint is currently gated behind
  Akamai’s `bm-verify` interstitial challenge (verified: the URL and ids
  are correct and work in a real browser, but a static request — even
  with valid session cookies carried from the roster page — is served
  the challenge, not the data). When challenged, the function now emits
  an informative `cli` warning and returns an empty tibble (via the new
  internal
  [`.ncaa_is_interstitial()`](https://billpetti.github.io/baseballr/reference/dot-ncaa_is_interstitial.md)
  guard) instead of silently scraping a table-less page.
- [`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md)
  returns data for FanGraphs’ handedness-split leaderboards
  (`month = 13` for vs LHP, `month = 14` for vs RHP) instead of `NULL`
  ([\#323](https://github.com/billpetti/baseballr/issues/323)). The
  split boards return a much narrower column projection (~83-97 columns)
  than the full board (~475), and the function’s
  [`rename()`](https://dplyr.tidyverse.org/reference/rename.html)/[`select()`](https://dplyr.tidyverse.org/reference/select.html)
  referenced columns absent from that projection, so the parse errored
  and was swallowed to `NULL`. The leading rename and column selection
  now use
  [`dplyr::any_of()`](https://tidyselect.r-lib.org/reference/all_of.html),
  so a column missing from a narrower split is skipped rather than
  failing the whole parse. The same
  [`any_of()`](https://tidyselect.r-lib.org/reference/all_of.html)
  hardening was applied to
  [`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md)
  and
  [`fg_fielder_leaders()`](https://billpetti.github.io/baseballr/reference/fg_fielder_leaders.md),
  which shared the strict
  [`select()`](https://dplyr.tidyverse.org/reference/select.html) /
  [`rename()`](https://dplyr.tidyverse.org/reference/rename.html)
  pattern (verified live: `fg_pitcher_leaders(month = "13")` returns
  data).
- [`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md),
  [`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md),
  [`fg_fielder_leaders()`](https://billpetti.github.io/baseballr/reference/fg_fielder_leaders.md),
  [`fg_team_batter()`](https://billpetti.github.io/baseballr/reference/fg_team_batter.md),
  [`fg_team_pitcher()`](https://billpetti.github.io/baseballr/reference/fg_team_pitcher.md),
  and
  [`fg_team_fielder()`](https://billpetti.github.io/baseballr/reference/fg_team_fielder.md)
  now honor `startdate`/`enddate` out of the box
  ([\#326](https://github.com/billpetti/baseballr/issues/326)).
  FanGraphs only applies a custom date range when `month = "1000"`, so
  supplying dates with the default `month = "0"` silently returned the
  full-season board. `month` is now set to `"1000"` automatically when a
  date range is requested without an explicit `month`, and the `month`
  documentation covers the special values (`"13"` vs LHP, `"14"` vs RHP,
  `"1000"` date range). Verified live: a 2023-03-26..2023-04-26 pull
  returns the date-ranged board (max 118 PA) instead of the full season
  (max 753 PA).
- [`ncaa_park_factor()`](https://billpetti.github.io/baseballr/reference/ncaa_park_factor.md)
  no longer errors mid-pipeline when the NCAA schedule is unavailable
  ([\#302](https://github.com/billpetti/baseballr/issues/302)).
  [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md)
  can come back empty – `stats.ncaa.org` rate-limits / blocks automated
  requests and its schedule schema has drifted – which left the schedule
  frame without the `home_team_id` / score columns the function mutates
  on, throwing a confusing `Column 'home_team_id' not found`
  (historically `'opponent' not found`). The function now guards the
  schedule frame and returns an empty result with an informative `cli`
  warning instead, in line with the rest of the package.
- [`fg_guts()`](https://billpetti.github.io/baseballr/reference/fg_guts.md),
  [`fg_park()`](https://billpetti.github.io/baseballr/reference/fg_park.md),
  and
  [`fg_park_hand()`](https://billpetti.github.io/baseballr/reference/fg_park.md)
  return data again. FanGraphs replaced the legacy ASP.NET grid (HTML id
  `GutsBoard1_dg1_ctl00`) with a modern `.table-scroll` data grid, so
  the hard-coded id selector matched nothing; they now target the
  current grid, use `https://`, and fetch through the okhttp User-Agent
  (below) so the Cloudflare challenge doesn’t block them.
- **All FanGraphs functions return data again** under FanGraphs’ current
  Cloudflare posture. As of 2026-06-03 FanGraphs serves a Cloudflare JS
  challenge (HTTP 403, `cf-mitigated: challenge`) to *every*
  unrecognized client — including the plain/library `User-Agent` that
  previously worked — and no header/TLS tweak passes it (it requires a
  JS runtime). The challenge exempts the okhttp client the FanGraphs
  mobile app uses, so the FanGraphs requests now send
  `User-Agent: okhttp/4.12.0` and get HTTP 200 with normal JSON. A
  dedicated internal `fg_api_call()` helper (okhttp UA) carries the
  leaders/team functions
  ([`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md),
  [`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md),
  [`fg_fielder_leaders()`](https://billpetti.github.io/baseballr/reference/fg_fielder_leaders.md),
  [`fg_team_batter()`](https://billpetti.github.io/baseballr/reference/fg_team_batter.md),
  [`fg_team_pitcher()`](https://billpetti.github.io/baseballr/reference/fg_team_pitcher.md),
  [`fg_team_fielder()`](https://billpetti.github.io/baseballr/reference/fg_team_fielder.md));
  the game-log functions
  ([`fg_batter_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_batter_game_logs.md),
  [`fg_pitcher_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_game_logs.md),
  [`fg_milb_batter_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_milb_batter_game_logs.md),
  [`fg_milb_pitcher_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_milb_pitcher_game_logs.md))
  and the `.aspx` scrapers send the same UA. The shared `mlb_api_call()`
  keeps its plain package UA for the MLB Stats API (which ignores it).
  ([\#404](https://github.com/billpetti/baseballr/issues/404),
  [\#402](https://github.com/billpetti/baseballr/issues/402),
  [\#397](https://github.com/billpetti/baseballr/issues/397),
  [\#389](https://github.com/billpetti/baseballr/issues/389),
  [\#385](https://github.com/billpetti/baseballr/issues/385),
  [\#384](https://github.com/billpetti/baseballr/issues/384),
  [\#373](https://github.com/billpetti/baseballr/issues/373),
  [\#369](https://github.com/billpetti/baseballr/issues/369),
  [\#361](https://github.com/billpetti/baseballr/issues/361),
  [\#358](https://github.com/billpetti/baseballr/issues/358),
  [\#353](https://github.com/billpetti/baseballr/issues/353),
  [\#349](https://github.com/billpetti/baseballr/issues/349),
  [\#343](https://github.com/billpetti/baseballr/issues/343); okhttp-UA
  approach from PR
  [\#405](https://github.com/billpetti/baseballr/issues/405).)

#### Documentation

- Added a `description` column to the `@return` tables of all
  currently-returning functions (matching the `wehoop`/`hoopR`
  documentation style), regenerated from live API responses so columns,
  types, and descriptions reflect the current output.

#### Internal / infrastructure

- Migrated the entire HTTP layer from `httr` to `httr2` and dropped
  `httr` as a dependency.
  [`httr::modify_url()`](https://httr.r-lib.org/reference/modify_url.html)
  -\>
  [`httr2::url_modify_query()`](https://httr2.r-lib.org/reference/url_modify.html);
  the MLB/FanGraphs helpers and the NCAA helpers
  ([`request_with_proxy()`](https://billpetti.github.io/baseballr/reference/request_with_proxy.md)
  / `check_status()`) now use
  [`httr2::request()`](https://httr2.r-lib.org/reference/request.html) /
  `req_retry()` / `req_perform()` / `resp_body_string()` /
  `resp_status()`.
  [`request_with_proxy()`](https://billpetti.github.io/baseballr/reference/request_with_proxy.md)
  gained a `proxy` argument (a URL string or a list of
  \[httr2::req_proxy()\] args, defaulting to
  `getOption("baseballr.proxy")`) for routing NCAA requests through a
  proxy.
- Migrated the package’s internal code from the magrittr pipe (`%>%`) to
  the native pipe (`|>`); `Depends` is now `R (>= 4.1.0)`.
- User-facing messages migrated to the `cli` package.
- Column selections that drop known-transient columns now use
  [`dplyr::any_of()`](https://tidyselect.r-lib.org/reference/all_of.html)
  for resilience to upstream schema drift.
- Added project documentation and community health files (`CLAUDE.md`,
  `CONTRIBUTING.md`, `CODE_OF_CONDUCT.md`,
  `.github/copilot-instructions.md`, pull request template), refreshed
  the `_pkgdown.yml` reference index, and updated GitHub Actions
  workflows to current (Node 20-compatible) action versions.

## baseballr 1.6.0

CRAN release: 2024-01-16

Primarily focused on parameter changes to the `fg_*()` functions to
allow for more flexible data retrieval. See below for details.

The parameters are now as follows for the leaderboard functions:

- `age` (integer) Age of players
- `pos` (character) Position of players, defaults to “all”. To exclude
  pitchers, use “np”.
- `stats` (character) Statistic to return. Defaults to “bat”.
- `lg` (character) League to return. Defaults to “all”. Options are
  “al”, “nl”, or “all”.
- `qual` (character) Whether you want only batters/pitchers that
  qualified in a given - season, or the minimum number of plate
  appearances for inclusion. If you only want - qualified hitters, use
  qual. If a minimum number of plate appearaces/innings - pitched, use
  the number desired. Defaults to “y”.
- `startseason` (character) Season for which you want to scrape the
  data.
- `endseason` (character) Last season for which you want data.
- `startdate` (character) Start date for which you want data.
- `enddate` (character) End date for which you want data.
- `month` (character) Month for which you want data.
- `hand` (character) Handedness of batter. Options are “L”, “R”, or “B”.
  Empty string - returns all.
- `team` (character) Teams for which you want data, comma separated.
- `pageitems` (character) Number of items per page.
- `pagenum` (character) Page number.
- `ind` (character) Whether or not to break the seasons out individual,
  or roll them up together. 1 = split seasons, 0 = aggregate seasons.
- `rost` (character) Whether or not to include players on the roster. 1
  = include, 0 = - exclude.
- `players` (character) Whether or not to include players on the roster.
  1 = include only active roster players, 0 = exclude.
- `type` (character) Defaults to 8, which is the standard leaderboard.
  The values for - the leaderboards appear to go to from type = 0 to
  48+, which correspond to links - on the leaderboard page.
- `postseason` (logical) Whether or not to include postseason data. TRUE
  = include postseason, FALSE = exclude postseason.
- `sortdir` (character) Sort direction. Options are “asc” or “desc” or
  “default”.
- `sortstat` (character) Sort by stat. Default is “WAR”.

This change affects the following functions: -
[`fg_team_batter()`](https://billpetti.github.io/baseballr/reference/fg_team_batter.md) -
[`fg_team_pitcher()`](https://billpetti.github.io/baseballr/reference/fg_team_pitcher.md) -
[`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md) -
[`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md)

## baseballr 1.5.0

CRAN release: 2023-03-21

#### Major NCAA function changes

**New Functions**

Adds the following NCAA baseball functions:

- [`ncaa_teams()`](https://billpetti.github.io/baseballr/reference/ncaa_teams.md)
- [`load_ncaa_baseball_teams()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_teams.md)
- [`load_ncaa_baseball_season_ids()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_season_ids.md)
- [`load_ncaa_baseball_schedule()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_schedule.md)
- [`load_ncaa_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/load_ncaa_baseball_pbp.md)
- [`ncaa_pbp()`](https://billpetti.github.io/baseballr/reference/ncaa_pbp.md)
  (see below)
- [`ncaa_roster()`](https://billpetti.github.io/baseballr/reference/ncaa_roster.md)
  (see below)
- [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  (see below)

**Parameter Changes**

- `ncaa_*()` functions now return `team_id` and `team_name` instead of
  `school_id` and `school`
- `ncaa_*()` functions now uniformly use `team_id` instead of `teamid`,
  `year` (vs. `team_year`). This affects the following functions:
  - [`ncaa_roster()`](https://billpetti.github.io/baseballr/reference/ncaa_roster.md)
  - [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md)
  - [`ncaa_park_factor()`](https://billpetti.github.io/baseballr/reference/ncaa_park_factor.md)
  - [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
- [`ncaa_lineups()`](https://billpetti.github.io/baseballr/reference/ncaa_lineups.md)
  function removes the `year` parameter (was unnecessary)
- Add `proxy` rlang dots option for passing
  \`[`httr::use_proxy()`](https://httr.r-lib.org/reference/use_proxy.html)
  option to `ncaa_*()` functions

**Function Aliasing**

- [`ncaa_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/get_ncaa_baseball_pbp.md)
  has been aliased to
  [`ncaa_pbp()`](https://billpetti.github.io/baseballr/reference/ncaa_pbp.md)
  for naming consistency
- [`ncaa_baseball_roster()`](https://billpetti.github.io/baseballr/reference/get_ncaa_baseball_roster.md)
  has been aliased to
  [`ncaa_roster()`](https://billpetti.github.io/baseballr/reference/ncaa_roster.md)
  for naming consistency
- [`ncaa_scrape()`](https://billpetti.github.io/baseballr/reference/ncaa_scrape.md)
  has been aliased to
  [`ncaa_team_player_stats()`](https://billpetti.github.io/baseballr/reference/ncaa_team_player_stats.md)
  for more descriptive naming

**Notes**

- [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md)
  runs much slower because it is gathering the information on all of the
  game play-by-play URLs for each game to get a proper `game_pbp_id`
  link as opposed to the `contest_id` link alone. These additional
  values are returned as `game_pbp_id` and `game_pbp_url` which can also
  now be used in the
  [`ncaa_pbp()`](https://billpetti.github.io/baseballr/reference/ncaa_pbp.md)
  function.

#### Other Fixes

- [`chadwick_player_lu()`](https://billpetti.github.io/baseballr/reference/chadwick_player_lu.md)
  function updated to address data source change
- Under the hood fixes for mlb_venues(), fg_team_batter(),
  fg_team_pitcher(), fg_batter_leaders(), fg_pitcher_leaders(),
  chadwick_player_lu()

## baseballr 1.4.0

- Minor updates under the hood for tidyselect version changes affecting
  dplyr and tidyr functions under the hood

## baseballr 1.3.0

CRAN release: 2022-09-09

- Vignette contributed by [@camdenk](https://github.com/camdenk), *Using
  Statcast Pitch Data*.  
- [`sptrc_league_payrolls()`](https://billpetti.github.io/baseballr/reference/sptrc_league_payrolls.md)
  function added (contributed by [@camdenk](https://github.com/camdenk))
- `sptrc_team_active_payrolls()` function added (contributed by
  [@camdenk](https://github.com/camdenk))
- [`fg_team_batter()`](https://billpetti.github.io/baseballr/reference/fg_team_batter.md)
  function added (contributed by [@camdenk](https://github.com/camdenk))
- [`fg_team_pitcher()`](https://billpetti.github.io/baseballr/reference/fg_team_pitcher.md)
  function added (contributed by [@camdenk](https://github.com/camdenk))
- Updates documentation per CRAN’s request

## baseballr 1.2.0

CRAN release: 2022-04-25

- Removed two `pitchRx`-dependent functions, updated retrosheet function
  and documentation
- Removed `edge_scrape()` and `edge_scrape_split()` from package. See
  `data-raw/archived/` for the last updated script. These may be
  re-visited at a later date with improved data repository maturity.
- Retrosheet functions updated to use tempdir()/tempfile() methods by
  default. Will need to specify a working directory to enable old
  functionality in which files are written to disk permanently. New
  default functionality is to return a named list with two tibbles per
  year specified: ‘events’ and ‘rosters’.

## baseballr 1.1.0

### ~82 MLB Stats API functions added

| name | file |
|:---|:---|
| [`mlb_all_star_ballots()`](https://billpetti.github.io/baseballr/reference/mlb_all_star_ballots.md) | R/mlb_all_star_ballots.R |
| [`mlb_all_star_final_vote()`](https://billpetti.github.io/baseballr/reference/mlb_all_star_final_vote.md) | R/mlb_all_star_final_vote.R |
| [`mlb_all_star_write_ins()`](https://billpetti.github.io/baseballr/reference/mlb_all_star_write_ins.md) | R/mlb_all_star_write_ins.R |
| [`mlb_attendance()`](https://billpetti.github.io/baseballr/reference/mlb_attendance.md) | R/mlb_attendance.R |
| [`mlb_awards()`](https://billpetti.github.io/baseballr/reference/mlb_awards.md) | R/mlb_awards.R |
| [`mlb_awards_recipient()`](https://billpetti.github.io/baseballr/reference/mlb_awards_recipient.md) | R/mlb_awards_recipient.R |
| [`mlb_baseball_stats()`](https://billpetti.github.io/baseballr/reference/mlb_baseball_stats.md) | R/mlb_baseball_stats.R |
| [`mlb_conferences()`](https://billpetti.github.io/baseballr/reference/mlb_conferences.md) | R/mlb_conferences.R |
| [`mlb_divisions()`](https://billpetti.github.io/baseballr/reference/mlb_divisions.md) | R/mlb_divisions.R |
| [`mlb_draft_latest()`](https://billpetti.github.io/baseballr/reference/mlb_draft_latest.md) | R/mlb_draft_latest.R |
| [`mlb_draft_prospects()`](https://billpetti.github.io/baseballr/reference/mlb_draft_prospects.md) | R/mlb_draft_prospects.R |
| [`mlb_event_types()`](https://billpetti.github.io/baseballr/reference/mlb_event_types.md) | R/mlb_event_types.R |
| [`mlb_fielder_detail_types()`](https://billpetti.github.io/baseballr/reference/mlb_fielder_detail_types.md) | R/mlb_fielder_detail_types.R |
| [`mlb_game_changes()`](https://billpetti.github.io/baseballr/reference/mlb_game_changes.md) | R/mlb_game_changes.R |
| [`mlb_game_content()`](https://billpetti.github.io/baseballr/reference/mlb_game_content.md) | R/mlb_game_content.R |
| [`mlb_game_context_metrics()`](https://billpetti.github.io/baseballr/reference/mlb_game_context_metrics.md) | R/mlb_game_context_metrics.R |
| [`mlb_game_linescore()`](https://billpetti.github.io/baseballr/reference/mlb_game_linescore.md) | R/mlb_game_linescore.R |
| [`mlb_game_pace()`](https://billpetti.github.io/baseballr/reference/mlb_game_pace.md) | R/mlb_game_pace.R |
| [`mlb_game_status_codes()`](https://billpetti.github.io/baseballr/reference/mlb_game_status_codes.md) | R/mlb_game_status_codes.R |
| [`mlb_game_timecodes()`](https://billpetti.github.io/baseballr/reference/mlb_game_timecodes.md) | R/mlb_game_timecodes.R |
| [`mlb_game_types()`](https://billpetti.github.io/baseballr/reference/mlb_game_types.md) | R/mlb_game_types.R |
| [`mlb_game_wp()`](https://billpetti.github.io/baseballr/reference/mlb_game_wp.md) | R/mlb_game_wp.R |
| [`mlb_high_low_stats()`](https://billpetti.github.io/baseballr/reference/mlb_high_low_stats.md) | R/mlb_high_low_stats.R |
| [`mlb_high_low_types()`](https://billpetti.github.io/baseballr/reference/mlb_high_low_types.md) | R/mlb_high_low_types.R |
| [`mlb_hit_trajectories()`](https://billpetti.github.io/baseballr/reference/mlb_hit_trajectories.md) | R/mlb_hit_trajectories.R |
| [`mlb_homerun_derby()`](https://billpetti.github.io/baseballr/reference/mlb_homerun_derby.md) | R/mlb_homerun_derby.R |
| [`mlb_homerun_derby_bracket()`](https://billpetti.github.io/baseballr/reference/mlb_homerun_derby_bracket.md) | R/mlb_homerun_derby.R |
| [`mlb_homerun_derby_players()`](https://billpetti.github.io/baseballr/reference/mlb_homerun_derby_players.md) | R/mlb_homerun_derby.R |
| [`mlb_job_types()`](https://billpetti.github.io/baseballr/reference/mlb_job_types.md) | R/mlb_job_types.R |
| [`mlb_jobs()`](https://billpetti.github.io/baseballr/reference/mlb_jobs.md) | R/mlb_jobs.R |
| [`mlb_jobs_datacasters()`](https://billpetti.github.io/baseballr/reference/mlb_jobs_datacasters.md) | R/mlb_jobs_datacasters.R |
| [`mlb_jobs_official_scorers()`](https://billpetti.github.io/baseballr/reference/mlb_jobs_official_scorers.md) | R/mlb_jobs_official_scorers.R |
| [`mlb_jobs_umpires()`](https://billpetti.github.io/baseballr/reference/mlb_jobs_umpires.md) | R/mlb_jobs_umpires.R |
| [`mlb_languages()`](https://billpetti.github.io/baseballr/reference/mlb_languages.md) | R/mlb_languages.R |
| [`mlb_league()`](https://billpetti.github.io/baseballr/reference/mlb_league.md) | R/mlb_league.R |
| [`mlb_league_leader_types()`](https://billpetti.github.io/baseballr/reference/mlb_league_leader_types.md) | R/mlb_league_leader_types.R |
| [`mlb_logical_events()`](https://billpetti.github.io/baseballr/reference/mlb_logical_events.md) | R/mlb_logical_events.R |
| [`mlb_metrics()`](https://billpetti.github.io/baseballr/reference/mlb_metrics.md) | R/mlb_metrics.R |
| [`mlb_pbp_diff()`](https://billpetti.github.io/baseballr/reference/mlb_pbp_diff.md) | R/mlb_pbp_diff.R |
| [`mlb_people()`](https://billpetti.github.io/baseballr/reference/mlb_people.md) | R/mlb_people.R |
| [`mlb_people_free_agents()`](https://billpetti.github.io/baseballr/reference/mlb_people_free_agents.md) | R/mlb_people_free_agents.R |
| [`mlb_pitch_codes()`](https://billpetti.github.io/baseballr/reference/mlb_pitch_codes.md) | R/mlb_pitch_codes.R |
| [`mlb_pitch_types()`](https://billpetti.github.io/baseballr/reference/mlb_pitch_types.md) | R/mlb_pitch_types.R |
| [`mlb_player_game_stats()`](https://billpetti.github.io/baseballr/reference/mlb_player_game_stats.md) | R/mlb_player_game_stats.R |
| [`mlb_player_game_stats_current()`](https://billpetti.github.io/baseballr/reference/mlb_player_game_stats_current.md) | R/mlb_player_game_stats_current.R |
| [`mlb_player_status_codes()`](https://billpetti.github.io/baseballr/reference/mlb_player_status_codes.md) | R/mlb_player_status_codes.R |
| [`mlb_positions()`](https://billpetti.github.io/baseballr/reference/mlb_positions.md) | R/mlb_positions.R |
| [`mlb_probables()`](https://billpetti.github.io/baseballr/reference/mlb_probables.md) | R/mlb_probables.R |
| [`mlb_review_reasons()`](https://billpetti.github.io/baseballr/reference/mlb_review_reasons.md) | R/mlb_review_reasons.R |
| [`mlb_roster_types()`](https://billpetti.github.io/baseballr/reference/mlb_roster_types.md) | R/mlb_roster_types.R |
| [`mlb_rosters()`](https://billpetti.github.io/baseballr/reference/mlb_rosters.md) | R/mlb_rosters.R |
| [`mlb_runner_detail_types()`](https://billpetti.github.io/baseballr/reference/mlb_runner_detail_types.md) | R/mlb_runner_detail_types.R |
| [`mlb_schedule_event_types()`](https://billpetti.github.io/baseballr/reference/mlb_schedule_event_types.md) | R/mlb_schedule_event_types.R |
| [`mlb_schedule_games_tied()`](https://billpetti.github.io/baseballr/reference/mlb_schedule_games_tied.md) | R/mlb_schedule_games_tied.R |
| [`mlb_schedule_postseason()`](https://billpetti.github.io/baseballr/reference/mlb_schedule_postseason.md) | R/mlb_schedule_postseason.R |
| [`mlb_schedule_postseason_series()`](https://billpetti.github.io/baseballr/reference/mlb_schedule_postseason_series.md) | R/mlb_schedule_postseason_series.R |
| [`mlb_seasons()`](https://billpetti.github.io/baseballr/reference/mlb_seasons.md) | R/mlb_seasons.R |
| [`mlb_seasons_all()`](https://billpetti.github.io/baseballr/reference/mlb_seasons_all.md) | R/mlb_seasons_all.R |
| [`mlb_situation_codes()`](https://billpetti.github.io/baseballr/reference/mlb_situation_codes.md) | R/mlb_situation_codes.R |
| [`mlb_sky()`](https://billpetti.github.io/baseballr/reference/mlb_sky.md) | R/mlb_sky.R |
| [`mlb_sports()`](https://billpetti.github.io/baseballr/reference/mlb_sports.md) | R/mlb_sports.R |
| [`mlb_sports_info()`](https://billpetti.github.io/baseballr/reference/mlb_sports_info.md) | R/mlb_sports_info.R |
| [`mlb_sports_players()`](https://billpetti.github.io/baseballr/reference/mlb_sports_players.md) | R/mlb_sports_players.R |
| [`mlb_standings()`](https://billpetti.github.io/baseballr/reference/mlb_standings.md) | R/mlb_standings.R |
| [`mlb_standings_types()`](https://billpetti.github.io/baseballr/reference/mlb_standings_types.md) | R/mlb_standings_types.R |
| [`mlb_stat_groups()`](https://billpetti.github.io/baseballr/reference/mlb_stat_groups.md) | R/mlb_stat_groups.R |
| [`mlb_stat_types()`](https://billpetti.github.io/baseballr/reference/mlb_stat_types.md) | R/mlb_stat_types.R |
| [`mlb_stats()`](https://billpetti.github.io/baseballr/reference/mlb_stats.md) | R/mlb_stats.R |
| [`mlb_stats_leaders()`](https://billpetti.github.io/baseballr/reference/mlb_stats_leaders.md) | R/mlb_stats_leaders.R |
| [`mlb_team_affiliates()`](https://billpetti.github.io/baseballr/reference/mlb_team_affiliates.md) | R/mlb_team_affiliates.R |
| [`mlb_team_alumni()`](https://billpetti.github.io/baseballr/reference/mlb_team_alumni.md) | R/mlb_team_alumni.R |
| [`mlb_team_coaches()`](https://billpetti.github.io/baseballr/reference/mlb_team_coaches.md) | R/mlb_team_coaches.R |
| [`mlb_team_history()`](https://billpetti.github.io/baseballr/reference/mlb_team_history.md) | R/mlb_team_history.R |
| [`mlb_team_info()`](https://billpetti.github.io/baseballr/reference/mlb_team_info.md) | R/mlb_team_info.R |
| [`mlb_team_leaders()`](https://billpetti.github.io/baseballr/reference/mlb_team_leaders.md) | R/mlb_team_leaders.R |
| [`mlb_team_personnel()`](https://billpetti.github.io/baseballr/reference/mlb_team_personnel.md) | R/mlb_team_personnel.R |
| [`mlb_team_stats()`](https://billpetti.github.io/baseballr/reference/mlb_team_stats.md) | R/mlb_team_stats.R |
| [`mlb_teams()`](https://billpetti.github.io/baseballr/reference/mlb_teams.md) | R/mlb_teams.R |
| [`mlb_teams_stats()`](https://billpetti.github.io/baseballr/reference/mlb_teams_stats.md) | R/mlb_teams_stats.R |
| [`mlb_teams_stats_leaders()`](https://billpetti.github.io/baseballr/reference/mlb_teams_stats_leaders.md) | R/mlb_teams_stats_leaders.R |
| [`mlb_venues()`](https://billpetti.github.io/baseballr/reference/mlb_venues.md) | R/mlb_venues.R |
| [`mlb_wind_direction_codes()`](https://billpetti.github.io/baseballr/reference/mlb_wind_direction_codes.md) | R/mlb_wind_direction_codes.R |

- baseballr, as of v1.1.0, is a full MLB Stats API wrapper with access
  to 85+ endpoints

## baseballr 1.0.1

- Update `ncaa_season_id_lu` for 2022 season.

## baseballr 1.0.0

### Function Naming Convention Change

| legacy_name | new_name | file |
|:---|:---|:---|
| daily_batter_bref | [`bref_daily_batter()`](https://billpetti.github.io/baseballr/reference/bref_daily_batter.md) | R/bref_daily_batter.R |
| daily_pitcher_bref | [`bref_daily_pitcher()`](https://billpetti.github.io/baseballr/reference/bref_daily_pitcher.md) | R/bref_daily_pitcher.R |
| standings_on_date_bref | [`bref_standings_on_date()`](https://billpetti.github.io/baseballr/reference/bref_standings_on_date.md) | R/bref_standings_on_date.R |
| team_results_bref | [`bref_team_results()`](https://billpetti.github.io/baseballr/reference/bref_team_results.md) | R/bref_team_results.R |
| get_chadwick_lu | [`chadwick_player_lu()`](https://billpetti.github.io/baseballr/reference/chadwick_player_lu.md) | R/chadwick_player_lu.R |
| batter_game_logs_fg | [`fg_batter_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_batter_game_logs.md) | R/fg_batter_game_logs.R |
| fg_bat_leaders | [`fg_batter_leaders()`](https://billpetti.github.io/baseballr/reference/fg_batter_leaders.md) | R/fg_batter_players.R |
| milb_batter_game_logs_fg | [`fg_milb_batter_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_milb_batter_game_logs.md) | R/fg_milb_batter_game_logs.R |
| milb_pitcher_game_logs_fg | [`fg_milb_pitcher_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_milb_pitcher_game_logs.md) | R/fg_milb_pitcher_game_logs.R |
| pitcher_game_logs_fg | [`fg_pitcher_game_logs()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_game_logs.md) | R/fg_pitcher_game_logs.R |
| fg_pitch_leaders | [`fg_pitcher_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitcher_leaders.md) | R/fg_pitcher_leaders.R |
| get_batting_orders | [`mlb_batting_orders()`](https://billpetti.github.io/baseballr/reference/mlb_batting_orders.md) | R/mlb_batting_orders.R |
| get_draft_mlb | [`mlb_draft()`](https://billpetti.github.io/baseballr/reference/mlb_draft.md) | R/mlb_draft.R |
| get_game_info_mlb | [`mlb_game_info()`](https://billpetti.github.io/baseballr/reference/mlb_game_info.md) | R/mlb_game_info.R |
| get_game_pks_mlb | [`mlb_game_pks()`](https://billpetti.github.io/baseballr/reference/mlb_game_pks.md) | R/mlb_game_pks.R |
| get_pbp_mlb | [`mlb_pbp()`](https://billpetti.github.io/baseballr/reference/mlb_pbp.md) | R/mlb_pbp.R |
| get_probables_mlb | [`mlb_probables()`](https://billpetti.github.io/baseballr/reference/mlb_probables.md) | R/mlb_probables.R |
| get_ncaa_baseball_pbp | [`ncaa_baseball_pbp()`](https://billpetti.github.io/baseballr/reference/get_ncaa_baseball_pbp.md) | R/ncaa_baseball_pbp.R |
| get_ncaa_baseball_roster | [`ncaa_baseball_roster()`](https://billpetti.github.io/baseballr/reference/get_ncaa_baseball_roster.md) | R/ncaa_baseball_roster.R |
| get_ncaa_game_logs | [`ncaa_game_logs()`](https://billpetti.github.io/baseballr/reference/ncaa_game_logs.md) | R/ncaa_game_logs.R |
| get_ncaa_lineups | [`ncaa_lineups()`](https://billpetti.github.io/baseballr/reference/ncaa_lineups.md) | R/ncaa_lineups.R |
| get_ncaa_park_factor | [`ncaa_park_factor()`](https://billpetti.github.io/baseballr/reference/ncaa_park_factor.md) | R/ncaa_park_factor.R |
| get_ncaa_schedule_info | [`ncaa_schedule_info()`](https://billpetti.github.io/baseballr/reference/ncaa_schedule_info.md) | R/ncaa_schedule_info.R |
| school_id_lu | [`ncaa_school_id_lu()`](https://billpetti.github.io/baseballr/reference/ncaa_school_id_lu.md) | R/ncaa_school_id_lu.R |
| get_retrosheet_data | [`retrosheet_data()`](https://billpetti.github.io/baseballr/reference/retrosheet_data.md) | R/retrosheet_data.R |
| get_game_info_sup_petti | [`load_game_info_sup()`](https://billpetti.github.io/baseballr/reference/load_game_info_sup.md) | R/load_game_info_sup.R |
| get_umpire_ids_petti | [`load_umpire_ids()`](https://billpetti.github.io/baseballr/reference/load_umpire_ids.md) | R/load_umpire_ids.R |
| scrape_savant_leaderboards | [`statcast_leaderboards()`](https://billpetti.github.io/baseballr/reference/statcast_leaderboards.md) | R/sc_scrape_statcast_leaderboards.R |
| scrape_statcast_savant | [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md) | R/sc_scrape_statcast.R |
| scrape_statcast_savant_batter | [`statcast_search_batters()`](https://billpetti.github.io/baseballr/reference/statcast_search.md) | R/sc_scrape_statcast.R |
| scrape_statcast_savant_batter_all | [`statcast_search_batters()`](https://billpetti.github.io/baseballr/reference/statcast_search.md) | R/sc_scrape_statcast.R |
| scrape_statcast_savant_pitcher | [`statcast_search_pitchers()`](https://billpetti.github.io/baseballr/reference/statcast_search.md) | R/sc_scrape_statcast.R |
| scrape_statcast_savant_pitcher_all | [`statcast_search_pitchers()`](https://billpetti.github.io/baseballr/reference/statcast_search.md) | R/sc_scrape_statcast.R |

\``*`mlb_schedules()`function added * Removed`viz_gb_on_period()`from package. See`data-raw/archived/`for the last updated script. * Removed GameDay2 MLB API functions,`batter_boxscore()`and`pitcher_boxscore()`, from package. See`data-raw/archived/\`
for the last updated script.

## baseballr 0.9.92-93 (2021-11-16)

- minor fix for `ncaa_game_info()` function
- fixing `ncaa_game_log()` function
- fixing `ncaa_park_factors()` function
- improved responses to the FanGraphs game-log functions -
  [`batter_game_logs_fg()`](https://billpetti.github.io/baseballr/reference/batter_game_logs_fg.md),
  [`pitcher_game_logs_fg()`](https://billpetti.github.io/baseballr/reference/pitcher_game_logs_fg.md),
  [`milb_batter_game_logs_fg()`](https://billpetti.github.io/baseballr/reference/milb_batter_game_logs_fg.md),
  [`milb_pitcher_game_logs_fg()`](https://billpetti.github.io/baseballr/reference/milb_pitcher_game_logs_fg.md)

## baseballr 0.9.9-0.9.91 (2021-06-25)

- A great many under-the-hood fixes to bring more of the package in-line
  for submission to CRAN

## baseballr 0.8 (2020-05-15)

### New Functions

Thanks to [Robert Frey](https://github.com/robert-frey), we’ve added a
new function that allows the user to calculate park factors at the NCAA
level.

`get_ncaa_park_factors` takes two arguments; `teamid`, `years`, and
`type`. Users can submit a single year or multiple years (recommended)
and uses a team’s schedule with results to calculate their home park’s
factors. Also, if a user selects `conference` as the type, the park
factor will be adjusted based on the number of teams in a conference.
This has the practical effect of suggesting more regression should be
applied to players who play against fewer teams in fewer parks.

The function will return two versions of the park factor: the `base_pf`
and the `final_pf`, which simply takes the `base_pf` and applies an
adjustment that is based on [FanGraphs’
method](https://library.fangraphs.com/park-factors-5-year-regressed/):

    get_ncaa_park_factor(736, c(2017:2019),type = "conference")
          school home_game away_game runs_scored_home runs_allowed_home runs_scored_away
    1 Vanderbilt       104        91              782               416              591
      runs_allowed_away base_pf home_game_adj final_pf
    1               426   1.028         1.013    1.011

    get_ncaa_park_factor(736, c(2017:2019),type = "division")
          school home_game away_game runs_scored_home runs_allowed_home runs_scored_away
    1 Vanderbilt       104        91              782               416              591
      runs_allowed_away base_pf home_game_adj final_pf
    1               426   1.031         1.014    1.011

    get_ncaa_park_factor(736, c(2015:2019),type = "division")
          school home_game away_game runs_scored_home runs_allowed_home runs_scored_away
    1 Vanderbilt       175       154             1314               658              951
      runs_allowed_away base_pf home_game_adj final_pf
    1               680   1.209         1.098    1.093

### Fixes and Updates

- [Shane Piesik](https://github.com/shanepiesik) made some changes to
  the `scrape_statcast_savant` function. The function should now be
  easier to use in a loop or map when combining payloads, and more
  importantly the data should read in faster thanks to swapping in
  `vroom`.

- The `master_ncaa_team_lu` was updated by Robert Frey. For some reason,
  the NCAA website that had the 2019 Division 1 information has
  disappeared, and when I rebuilt the table at the beginning of 2020 it
  led to tons of `NA` values for those teams that year. Thanks to Robert
  for manually fixing.

### Other

Messages have been added to all functions that pull data from
[FanGraphs.com](https://plus.fangraphs.com/product/fangraphs-membership/?switch-subscription=254671&item=85029&_wcsnonce=62a468b8ba&auto-switch=true)
and
[Baseball-Reference.com](https://www.sports-reference.com/stathead/).
The messages ask users to support both sites through their paid
subscription services. Please consider supporting both, especially if
you are using `baseballr` to pull data from their sites.

## baseballr 0.7 (2020-01-07)

### New Functions

This release of [`baseballr`](https://github.com/BillPetti/baseballr)
includes functions that allow a user to query data through MLB’s stats
api at the minor league level.

You can view a look up table with
[`?get_game_pks_mlb`](https://billpetti.github.io/baseballr/reference/get_game_pks_mlb.md)
to get the appropriate IDs for each level, but I’ll post them here as
well (this is not comprehensive):

| 1    | MLB                  |
|------|----------------------|
| 11   | Triple-A             |
| 12   | Double-A             |
| 13   | Class A Advanced     |
| 14   | Class A              |
| 15   | Class A Short Season |
| 5442 | Rookie Advanced      |
| 16   | Rookie               |
| 17   | Winter League        |

Game information can be acquired using the `get_game_pks_mlb` function,
along with the level for which you want games:

    games <- get_game_pks_mlb(date = '2019-05-01',
                              level_ids = c(11, 12))

    games %>%
      select(game_pk, gameDate, teams.away.team.name, teams.home.team.name) %>%
      slice(1:10)

       game_pk             gameDate      teams.away.team.name  teams.home.team.name
    1   579921 2019-05-01T16:05:00Z        Round Rock Express Oklahoma City Dodgers
    2   579919 2019-05-01T03:33:00Z        Round Rock Express Oklahoma City Dodgers
    3   584340 2019-05-01T21:30:00Z        Midland RockHounds        Tulsa Drillers
    4   584269 2019-05-01T03:33:00Z        Midland RockHounds        Tulsa Drillers
    5   579571 2019-05-01T21:38:00Z      San Antonio Missions             Iowa Cubs
    6   579570 2019-05-01T03:33:00Z      San Antonio Missions             Iowa Cubs
    7   571587 2019-05-01T14:30:00Z            Erie SeaWolves         Altoona Curve
    8   572288 2019-05-01T14:30:00Z New Hampshire Fisher Cats       Trenton Thunder
    9   575163 2019-05-01T14:35:00Z             Norfolk Tides          Durham Bulls
    10  575655 2019-05-01T14:35:00Z           Louisville Bats       Toledo Mud Hens

You can also use the `get_game_info_mlb` function to grab additional
info on each game, such as weather and (in some cases) attendance:

    map_df(.x = games$game_pk[1:10],
           ~get_game_info_mlb(.x)) %>%
      select(game_date, venue_name, temperature, other_weather, wind)

    # A tibble: 10 x 5
       game_date  venue_name                 temperature other_weather wind
       <chr>      <chr>                      <chr>       <chr>         <chr>
     1 2019-05-01 Chickasaw Bricktown Ballp… 63          Cloudy        4 mph, R To L
     2 2019-05-01 Chickasaw Bricktown Ballp… 72          Cloudy        13 mph, R To L
     3 2019-05-01 ONEOK Field                77          Overcast      14 mph, In Fro…
     4 2019-05-01 ONEOK Field                74          clear         14 mph, In Fro…
     5 2019-05-01 Principal Park             54          Overcast      3 mph, In From…
     6 2019-05-01 Principal Park             53          Overcast      1 mph, Calm
     7 2019-05-01 Peoples Natural Gas Field  58          Overcast      7 mph, In From…
     8 2019-05-01 ARM & HAMMER Park          55          Overcast      5 mph, L To R
     9 2019-05-01 Durham Bulls Athletic Park 70          Partly Cloudy 7 mph, In From…
    10 2019-05-01 Fifth Third Field          59          Cloudy        7 mph, R To L  

Once you have the `game_pk` IDs grabbing the pbp data is very simple.
All you need to do is pass the `game_pk` of interest to the
`get_pbp_mlb` function.

Let’s say you interested in the Gwinnett Stripers versus the Charlotte
Knights:

    payload <- get_pbp_mlb(575589)

The function will return a data frame with 131 columns. Data
availability will vary depending on the park and the league level, as
most sensor data is not available in minor league parks via this API.
Also note that the column names have mostly been left as-is and there
are likely duplicate columns in terms of the information they provide. I
plan to clean the output up down the road, but for now I am leaving the
majority as-is.

Some of the columns of interest at the minor league level are:

- `pitchNumber` and `atBatIndex`: the pitch number within a given plate
  appearance and the plate appearance within a given game.
- `pitchData.coordinates.x` and `pitchData.coordinates.y`: the x,z
  coordinates of the pitch as it crosses the plate. As far as I can
  tell, these are the pixel coordinates for a location that a stringer
  manually plots and likely need to be transformed and rotated to get a
  view of the pitch as it crosses the plate. I am working on figuring
  out an easy transformation to get them on the same scale as the MLB
  coordinates, but they appear different by park. I do believe you can
  multiple both by -1 and that will at least allow you to orient the
  coordinates correctly (i.e. catcher’s view)
- `details.call.code`, `details.call.description`, `result.event`,
  `result.eventType`, and `result.description`: these are similar to
  what we find with Statcast data–codes and detailed descriptions for
  what happened on a pitch or at the end of a plate appearance.
- `count.` variables that tell you how many balls, strikes, and outs
  before and after the pitch.
- `batter.id` and `pitcher.id`
- `matchup.batSide.code` and `matchup.pitchHand.code`: handedness of the
  batter and pitcher.
- A series of columns that tell you what the league and level is of both
  the home and away teams and includes their parent organizations.
- `batted.ball.result`, `hitData.coordinates.coordX`,
  `hitData.coordinates.coordY`, `hitData.trajectory`: various
  information about the batted ball. Of most interest will be the
  coordinate columns.

## baseballr 0.4 (2019-03-18)

The latest release of the
[`baseballr`](https://billpetti.github.io/baseballr/) package for `R`
includes a number of enhancements and bug fixes.

### New Functions

[`fg_pitch_leaders()`](https://billpetti.github.io/baseballr/reference/fg_pitch_leaders.md)

This function is the compliment to the
[`fg_bat_leaders()`](https://billpetti.github.io/baseballr/reference/fg_bat_leaders.md)
function, returning leaderboard information for pitchers from
FanGraphs.com.

In addition to noting the start and end years, along with qualified/IP
requirements, etc., you can note whether you want all pitchers,
starters, or just relievers using the `pitcher_type` argument.

- `pit` will give you all pitchers that meet your requirements
- `sta` gives you starters only
- `rel` gives you relievers only

&nbsp;

    fg_pitch_leaders(2018,2018, pitcher_type = "sta") %>% slice (1:10) %>% .[,1:10]

       playerid Seasons  #             Name      Team Age  W  L  ERA  G
    1     10954    2018  1     Jacob deGrom      Mets  30 10  9 1.70 32
    2     13543    2018  2      Blake Snell      Rays  25 21  5 1.89 31
    3     12703    2018  3     Trevor Bauer   Indians  27 12  6 2.26 27
    4     16149    2018  4       Aaron Nola  Phillies  25 17  6 2.37 33
    5      8700    2018  5 Justin Verlander    Astros  35 16  9 2.52 34
    6      3137    2018  6     Max Scherzer Nationals  33 18  7 2.53 33
    7      9803    2018  7    Miles Mikolas Cardinals  29 18  4 2.83 32
    8     16256    2018  8    Kyle Freeland   Rockies  25 17  7 2.85 33
    9     10811    2018  9 Mike Foltynewicz    Braves  26 13 10 2.85 31
    10    13125    2018 10      Gerrit Cole    Astros  27 15  5 2.88 32

`scrape_statcast_leaderboards()`

The `scrape_statcast_leaderboards()` function can be used to access all
of the leaderboards available from
[BaseballSavant](https://baseballsavant.mlb.com) as csv downloads. The
function isn’t doing anything too sophisticated; it simply builds the
appropriate url for the csv download based on a series of parameters and
then reads the csv into `R`.

Users specify which leaderboard they want to download using the
`leaderboard` argument. The following are currently available:

- `exit_velocity_barrels`
- `expected_statistics`
- `pitch_arsenal`
- `outs_above_average`
- `directional_oaa`
- `catch_probability`
- `pop_time`
- `sprint_speed`
- `running_splits_90_ft`

Each leaderboard has different parameters that can be specific to alter
the content of the downloads, but not all parameters work for every
leaderboard. (I would check the leaderboard interface on BaseballSavant
directly if you are not sure which ones to use.) Some of the
leaderboards do not include a variable for the `year` selected, so the
function will check if it exists and, if not, it will add a column based
on your parameter setting.

Here is an example of the `expected_statistics` leaderboard for pitchers
who faced at least 250 batters in 2018:

    payload <- scrape_savant_leaderboards(leaderboard = "expected_statistics",
                        year = 2018,
                        player_type = "pitcher",
                        min_pa = 250)

    payload %>%
        arrange(est_woba) %>%
        select(year:last_name, pa, woba:est_woba_minus_woba_diff)

        year last_name    pa  woba est_woba est_woba_minus_woba_diff
       <int> <chr>     <int> <dbl>    <dbl>                    <dbl>
     1  2018 Diaz        280 0.214    0.212                    0.002
     2  2018 Hader       306 0.219    0.229                   -0.01
     3  2018 Treinen     315 0.187    0.23                    -0.043
     4  2018 Ottavino    309 0.231    0.23                     0.001
     5  2018 Sale        617 0.237    0.232                    0.005
     6  2018 Verlander   833 0.26     0.236                    0.024
     7  2018 Betances    272 0.259    0.236                    0.023
     8  2018 Pressly     292 0.267    0.241                    0.026
     9  2018 deGrom      835 0.23     0.243                   -0.013
    10  2018 Scherzer    866 0.252    0.246                    0.006
    # ... with 264 more rows

[`milb_batter_game_logs_fg()`](https://billpetti.github.io/baseballr/reference/milb_batter_game_logs_fg.md)
[`milb_pitcher_game_logs_fg()`](https://billpetti.github.io/baseballr/reference/milb_pitcher_game_logs_fg.md)

These functions were contributed by [Mat
Adams](https://github.com/matawith1t), and they are similar to the game
log functions included in an earlier release except that they will
return minor league game logs for the player specified. The functions
take only two arguments: `playerid` and `year`. The `playerid` is the
minor league ID assigned by FanGraphs. This can be found in the url slug
for a minor league player’s page.

For example, here is the url for Vladimir Guerrero Jr.’s minor league
game logs:
<https://www.fangraphs.com/statsd.aspx?playerid=sa920245&position=3B&gds=&gde=>

You will see the `playerid=` portion of the url, and the actual ID
follows (i.e. sa920245).

    milb_batter_game_logs_fg(playerid = "sa920245", year = 2017) %>% slice(1:10)

                        name minor_playerid       Date Team Level  Opp  AVG G AB PA H
    1  Vladimir Guerrero Jr.       sa920245 2017-04-07  TOR   (A) @LAD .000 1  1  3 0
    2  Vladimir Guerrero Jr.       sa920245 2017-04-07  TOR   (A) @LAD .500 1  4  4 2
    3  Vladimir Guerrero Jr.       sa920245 2017-04-08  TOR   (A)  LAD .500 1  4  5 2
    4  Vladimir Guerrero Jr.       sa920245 2017-04-09  TOR   (A)  LAD .333 1  3  5 1
    5  Vladimir Guerrero Jr.       sa920245 2017-04-10  TOR   (A) @TBR .250 1  4  4 1
    6  Vladimir Guerrero Jr.       sa920245 2017-04-12  TOR   (A) @TBR .000 1  3  4 0
    7  Vladimir Guerrero Jr.       sa920245 2017-04-12  TOR   (A) @TBR .667 1  3  3 2
    8  Vladimir Guerrero Jr.       sa920245 2017-04-13  TOR   (A)  CLE .000 1  3  4 0
    9  Vladimir Guerrero Jr.       sa920245 2017-04-14  TOR   (A)  CLE .000 1  3  4 0
    10 Vladimir Guerrero Jr.       sa920245 2017-04-15  TOR   (A)  CLE .333 1  3  4 1

### Upgrades

[`ncaa_scrape()`](https://billpetti.github.io/baseballr/reference/ncaa_scrape.md) -
Updated to allow scraping of data for the 2019 season.

[`edge_code()`](https://billpetti.github.io/baseballr/reference/edge_code.md) -
Changes made to make function more compatible with
[BaseballSavant](https://baseballsavant.mlb.com) data. \## Bug Fixes

[`fg_bat_leaders()`](https://billpetti.github.io/baseballr/reference/fg_bat_leaders.md) -
`playerid` now returned as part of the data returned.

[`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md) -
Removed filter for `final pitch==1` when not grouping by plate
appearances.

## baseballr 0.3.4 (2018-05-29)

- Added a `NEWS.md` file to track changes to the package.

The latest release of the
[`baseballr`](https://billpetti.github.io/baseballr/) package for `R`
(0.3.4) includes a number of enhancements and bug fixes.

### New Functions

[`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md)

This function formats Baseball Savant data so that users can generate
the run expectancy for different base-out or count-base-out states. It
will also append the data frame with new variables necessary for
generating linear weights (see new function below). The only argument is
a data frame downloaded from Baseball Savant

Columns created and appended to Baseball Savant data:

- `final_pitch_game`: whether a pitch was the final one thrown in a game
- `final_pitch_inning`: whether a pitch is the final one thrown in an
  inning
- `final_pitch_at_bat`: whether a pitch is the final one thrown in an at
  bat
- `runs_scored_on_pitch`: how many runs scored as a result of the pitch
- `bat_score_start_inning`: the score for the batting team at the
  beginning of the inning
- `bat_score_end_inning`: the score for the batting team at the end of
  the inning
- `bat_score_after`: the score for the batting team after the pitch is
  thrown
- `cum_runs_in_inning`: how many cumulative runs have been scored from
  the beginning of the inning through the pitch
- `runs_to_end_inning`: how many runs were scored as a result of the
  pitch through the end of the inning
- `base_out_state` or `count_base_out_state`: the specific combination
  of base-outs or count-base-outs when the pitch was thrown
- `avg_re`: the average run expectancy of that base-out or
  count-base-out state
- `next_avg_re`: the average run expectancy of the base-out or
  count-base-out state that results from the pitch
- `change_re`: the change in run expectancy as a result of the pitch
- `re24`: the total change in run expectancy through the end of the
  inning resulting from the pitch based on the change in base-out or
  count-base-out state plus the number of runs scored as a result of the
  pitch/at bat

Example:

``` r
> x2016_statcast_re <- run_expectancy_code(x2016_statcast)

> sample_n(x2016_statcast_re, 10) %>%
    select(final_pitch_inning:re24) %>%
    glimpse()

Observations: 10
Variables: 11
$ final_pitch_inning     <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 1, 0
$ bat_score_start_inning <dbl> 1, 0, 5, 0, 3, 2, 1, 0, 0, 0
$ bat_score_end_inning   <dbl> 2, 0, 5, 1, 3, 2, 5, 0, 0, 2
$ cum_runs_in_inning     <dbl> 1, 0, 0, 0, 0, 0, 2, 0, 0, 1
$ runs_to_end_inning     <dbl> 0, 0, 0, 1, 0, 0, 2, 0, 0, 1
$ base_out_state         <chr> "2  outs,  1b _ _", "0  outs,  _ _ _", "0  outs...
$ avg_re                 <dbl> 0.2149885, 0.5057877, 0.5057877, 0.5057877, 0.5...
$ next_base_out_state    <chr> "2  outs,  1b 2b _", "1  outs,  _ _ _", "1  out...
$ next_avg_re            <dbl> 0.4063525, 0.2718802, 0.2718802, 0.8629357, 0.2...
$ change_re              <dbl> 0.1913640, -0.2339075, -0.2339075, 0.3571479, -...
$ re24                   <dbl> 0.1913640, -0.2339075, -0.2339075, 0.3571479, -...
```

`run_expectancy_table()`

This functions works with the `run_expectancy_code` function and does
the work of generating the run expectancy tables that are automatically
exported into the Global Environment

Example:

``` r
> x2016_statcast_re %>%
  run_expectancy_table() %>%
  print(n=Inf)

base_out_state     avg_re
<chr>               <dbl>
1 0  outs,  1b 2b 3b  2.13 
2 0  outs,  _ 2b 3b   1.95 
3 0  outs,  1b _ 3b   1.76 
4 1  outs,  1b 2b 3b  1.55 
5 0  outs,  1b 2b _   1.42 
6 1  outs,  _ 2b 3b   1.36 
7 0  outs,  _ _ 3b    1.36 
8 1  outs,  1b _ 3b   1.18 
9 0  outs,  _ 2b _    1.14 
10 1  outs,  _ _ 3b    0.951
11 1  outs,  1b 2b _   0.906
12 0  outs,  1b _ _    0.863
13 2  outs,  1b 2b 3b  0.689
14 1  outs,  _ 2b _    0.669
15 2  outs,  _ 2b 3b   0.525
16 1  outs,  1b _ _    0.520
17 0  outs,  _ _ _     0.506
18 2  outs,  1b _ 3b   0.456
19 2  outs,  1b 2b _   0.406
20 2  outs,  _ _ 3b    0.366
21 2  outs,  _ 2b _    0.299
22 1  outs,  _ _ _     0.272
23 2  outs,  1b _ _    0.215
24 2  outs,  _ _ _     0.106
```

[`linear_weights_savant()`](https://billpetti.github.io/baseballr/reference/linear_weights_savant.md)

This function works in tandem with
[`run_expectancy_code()`](https://billpetti.github.io/baseballr/reference/run_expectancy_code.md)
to generate linear weights for offensive events after the Baseball
Savant data has been properly formatted. Currently, the function will
return linear weights above average and linear weights above outs. It
does not apply any scaling to align with league wOBA. Users can do that
themselves if they like, or it may be added to a future version of the
function.

Example:

``` r

> x2016_statcast_re %>%
  linear_weights_savant() %>%
  print(n=Inf)

A tibble: 7 x 3
events       linear_weights_above_average linear_weights_above_outs
 <chr>                               <dbl>                     <dbl>
1 home_run                            1.38                      1.63 
2 triple                              1.00                      1.25 
3 double                              0.730                     0.980
4 single                              0.440                     0.690
5 hit_by_pitch                        0.320                     0.570
6 walk                                0.290                     0.540
7 outs                               -0.250                     0.   
```

I used Baseball Savant data from 2010-2015 and compared the linear
weights generated by `baseballr` to those by Tom Tango using retrosheet
data. `baseballr`’s weights are generally a little lower than what Tango
generated, but that could be due to a number of things, such as the data
source, code, etc., but the values appear reasonable enough to be
reliable:

| base_out_state   | baseballr_2010_2015 | tango_2010_2015 | diff  | %\_diff |
|------------------|---------------------|-----------------|-------|---------|
| 0 outs, 1b 2b 3b | 2.27                | 2.29            | -0.02 | -1%     |
| 0 outs, \_ 2b 3b | 1.96                | 1.96            | 0     | 0%      |
| 0 outs, 1b \_ 3b | 1.76                | 1.78            | -0.03 | -1%     |
| 1 outs, 1b 2b 3b | 1.51                | 1.54            | -0.03 | -2%     |
| 0 outs, 1b 2b \_ | 1.42                | 1.44            | -0.02 | -1%     |
| 0 outs, \_ \_ 3b | 1.38                | 1.38            | 0     | 0%      |
| 1 outs, \_ 2b 3b | 1.35                | 1.35            | 0     | 0%      |
| 1 outs, 1b \_ 3b | 1.1                 | 1.13            | -0.03 | -2%     |
| 0 outs, \_ 2b \_ | 1.09                | 1.1             | -0.01 | -1%     |
| 1 outs, \_ \_ 3b | 0.93                | 0.95            | -0.02 | -2%     |
| 1 outs, 1b 2b \_ | 0.86                | 0.88            | -0.02 | -3%     |
| 0 outs, 1b \_ \_ | 0.84                | 0.86            | -0.02 | -2%     |
| 2 outs, 1b 2b 3b | 0.71                | 0.75            | -0.04 | -5%     |
| 1 outs, \_ 2b \_ | 0.65                | 0.66            | -0.01 | -2%     |
| 2 outs, \_ 2b 3b | 0.54                | 0.58            | -0.04 | -7%     |
| 1 outs, 1b \_ \_ | 0.5                 | 0.51            | -0.01 | -2%     |
| 0 outs, \_ \_ \_ | 0.48                | 0.48            | 0     | -1%     |
| 2 outs, 1b \_ 3b | 0.45                | 0.48            | -0.03 | -7%     |
| 2 outs, 1b 2b \_ | 0.41                | 0.43            | -0.02 | -4%     |
| 2 outs, \_ \_ 3b | 0.33                | 0.35            | -0.02 | -6%     |
| 2 outs, \_ 2b \_ | 0.31                | 0.32            | -0.01 | -3%     |
| 1 outs, \_ \_ \_ | 0.25                | 0.25            | 0     | -1%     |
| 2 outs, 1b \_ \_ | 0.21                | 0.22            | -0.01 | -6%     |
| 2 outs, \_ \_ \_ | 0.1                 | 0.1             | 0     | -2%     |

We also had some great contributions by others that I’ve added into this
release:

[`label_statcast_imputed_data()`](https://billpetti.github.io/baseballr/reference/label_statcast_imputed_data.md)

[Ben Dilday](https://github.com/bdilday) again contributes with a cool
experimental function meant to tag batted ball cases where significant
imputation may have been used to generate some of the Statcast values by
MLBAM, i.e. `launch_speed` and `launch_angle`. You can read more about
Ben’s function [here](https://github.com/BillPetti/baseballr/pull/71).

[`fg_park()`](https://billpetti.github.io/baseballr/reference/fg_park.md)

[Sam Boysel](https://github.com/sboysel) updated the park factors
function so that it now includes the new columns added by FanGraphs
(5-year, 3-year, 1-year park factors) and ensures the column names are
correct

### Upgrades

[`fg_bat_leaders()`](https://billpetti.github.io/baseballr/reference/fg_bat_leaders.md)

- `playerid` now returned as part of the data returned.  
- Dozens of additional variables are also returned, including aggregate
  data from Pitch Info as well as contact type.

### Bug Fixes

[`process_statcast_payload()`](https://billpetti.github.io/baseballr/reference/process_statcast_payload.md) -
hc_x, hc_y are now converted to numeric

## baseballr 0.3.3 (2017-05-08)

The latest release of the
[`baseballr`](https://billpetti.github.io/baseballr/) package for `R`
includes a number of enhancement to acquiring data from [Baseball
Savant](https://baseballsavant.mlb.com) as well as minor grammatical
clean up in the documentation.

Previous functions `scrape_statcast_savant_batter` and
`scrape_statcast_savant_pitcher` allowed for the acquistion of data from
baseballsavant.com for a given player over a user-determined time frame.
However, this is somewhat inefficient if you want to acquire data on all
players over a given time frame.

Two new functions have been added, `scrape_statcast_savant_batter_all`
and `scrape_statcast_savant_pitcher_all`, that allow a user to acquire
data for either all pitchers or all hitters over a given time frame.

Both functions take only two arguments:

`start_date`: the first date for which the user wants records returned
`end_date`: the final date for which the user wants records returned

Remember, baseballsavant.com’s csv download option allows for about
50,000 records in a single query. That works out to roughly 10-12 days
of games. Longer time frames will take longer to download.

Example: acquire data for all batters from 2017-04-03 through 2017-04-10

``` r
> head(scrape_statcast_savant_batter_all('2017-04-03', '2017-04-10'))
[1] "These data are from BaseballSevant and are property of MLB Advanced Media, L.P. All rights reserved."
[1] "Grabbing data, this may take a minute..."
URL read and payload aquired successfully.
  pitch_type  game_date release_speed release_pos_x release_pos_z  player_name
1         FF 2017-04-10          92.7       -1.0367        5.7934   Eric Fryer
2         FF 2017-04-10          93.2       -0.9753        5.6007   Eric Fryer
3         FF 2017-04-10          93.0       -1.1196        5.6958   Eric Fryer
4         FF 2017-04-10          93.1       -0.9952        5.7978   Eric Fryer
5         SL 2017-04-10          83.4       -1.2385        5.8164   Eric Fryer
6         FF 2017-04-10          93.7       -1.0307        5.8740 Aledmys Diaz
  batter pitcher    events     description spin_dir spin_rate_deprecated
1 518700  518875 strikeout swinging_strike       NA                   NA
2 518700  518875      <NA>            ball       NA                   NA
3 518700  518875      <NA>            ball       NA                   NA
4 518700  518875      <NA> swinging_strike       NA                   NA
5 518700  518875      <NA>   called_strike       NA                   NA
6 649557  518875 field_out   hit_into_play       NA                   NA
  break_angle_deprecated break_length_deprecated zone
1                     NA                      NA    5
2                     NA                      NA   12
3                     NA                      NA   12
4                     NA                      NA    3
5                     NA                      NA    6
6                     NA                      NA    6
                                                      des game_type stand
1                      Eric Fryer strikes out swinging.           R     R
2                                                    <NA>         R     R
3                                                    <NA>         R     R
4                                                    <NA>         R     R
5                                                    <NA>         R     R
6 Aledmys Diaz flies out to right fielder Bryce Harper.           R     R
  p_throws home_team away_team type hit_location  bb_type balls strikes
1        R       WSH       STL    S         <NA>     <NA>     2       2
2        R       WSH       STL    B         <NA>     <NA>     1       2
3        R       WSH       STL    B         <NA>     <NA>     0       2
4        R       WSH       STL    S         <NA>     <NA>     0       1
5        R       WSH       STL    S         <NA>     <NA>     0       0
6        R       WSH       STL    X            9 fly_ball     0       1
  game_year   pfx_x  pfx_z plate_x plate_z on_3b on_2b  on_1b outs_when_up
1      2017 -0.4262 1.7261 -0.0042  2.9680    NA    NA 594824            2
2      2017  0.2420 1.3633  1.3747  3.5269    NA    NA 594824            2
3      2017  0.4912 1.6758  0.5389  4.3795    NA    NA 594824            2
4      2017  0.1924 1.7964  0.6868  3.5700    NA    NA 594824            2
5      2017 -0.1604 0.3532  0.6048  2.6308    NA    NA 594824            2
6      2017  0.5956 1.8068  0.4993  3.1386    NA    NA 594824            1
  inning inning_topbot   hc_x   hc_y tfs_deprecated tfs_zulu_deprecated
1      9           Top   <NA>   <NA>             NA                  NA
2      9           Top   <NA>   <NA>             NA                  NA
3      9           Top   <NA>   <NA>             NA                  NA
4      9           Top   <NA>   <NA>             NA                  NA
5      9           Top   <NA>   <NA>             NA                  NA
6      9           Top 186.56 105.27             NA                  NA
  pos2_person_id umpire         sv_id vx0 vy0 vz0 ax ay az sz_top sz_bot
1         446308     NA 170411_025210  NA  NA  NA NA NA NA 3.8420 1.5890
2         446308     NA 170411_025153  NA  NA  NA NA NA NA 3.5602 1.7127
3         446308     NA 170411_025133  NA  NA  NA NA NA NA 3.6761 1.6780
4         446308     NA 170411_025117  NA  NA  NA NA NA NA 3.6760 1.5040
5         446308     NA 170411_025104  NA  NA  NA NA NA NA 3.5139 1.6548
6         446308     NA 170411_025018  NA  NA  NA NA NA NA 3.9500 1.6810
  hit_distance_sc launch_speed launch_angle effective_speed release_spin_rate
1              NA           NA           NA          93.033              2285
2              NA           NA           NA          93.301              2323
3              NA           NA           NA          92.892              2322
4              NA           NA           NA          92.906              2324
5              NA           NA           NA          83.371                NA
6             266         87.5       47.444          93.529              2406
  release_extension game_pk pos1_person_id pos2_person_id.1 pos3_person_id
1             6.248  490201         518875           446308         475582
2             6.265  490201         518875           446308         475582
3             6.281  490201         518875           446308         475582
4             6.187  490201         518875           446308         475582
5             6.155  490201         518875           446308         475582
6             6.269  490201         518875           446308         475582
  pos4_person_id pos5_person_id pos6_person_id pos7_person_id pos8_person_id
1         502517         543685         452220         594809         572191
2         502517         543685         452220         594809         572191
3         502517         543685         452220         594809         572191
4         502517         543685         452220         594809         572191
5         502517         543685         452220         594809         572191
6         502517         543685         452220         594809         572191
  pos9_person_id release_pos_y estimated_ba_using_speedangle
1         547180       54.2491                         0.000
2         547180       54.2319                         0.000
3         547180       54.2163                         0.000
4         547180       54.3096                         0.000
5         547180       54.3420                         0.000
6         547180       54.2282                         0.007
  estimated_woba_using_speedangle woba_value woba_denom babip_value iso_value
1                           0.000       0.00          1           0         0
2                           0.000       <NA>       <NA>        <NA>      <NA>
3                           0.000       <NA>       <NA>        <NA>      <NA>
4                           0.000       <NA>       <NA>        <NA>      <NA>
5                           0.000       <NA>       <NA>        <NA>      <NA>
6                           0.008       0.00          1           0         0
  barrel
1     NA
2     NA
3     NA
4     NA
5     NA
6      0
```

## baseballr 0.3.2 (2017-09-12)

The latest release of the
[`baseballr`](https://billpetti.github.io/baseballr/) package for `R`
includes a number of enhancements and bug fixes.

In terms of new functions, `statline_from_statcast` allows users to take
raw pitch-by-pitch data from Statcast/PITCHf/x and calculate aggregated,
stat line-like output. Examples include count data such as number of
singles, doubles, etc., as well as rate metrics like Slugging and wOBA
on swings or contact.

The function only has two arguments:

- `df`: a data frame that includes pitch-by-pitch information. The
  function assumes the following columns are present: `events`,
  `description`, `game_date`, and `type`.
- `base`: base indicates what the denominator should be for the rate
  stats that are calculated. The function defaults to “swings”, but you
  can also choose to use “contact”

Here is an example using all data from the week of 2017-09-04. Here, we
want to see a statline for all hitters based on swings:

``` r
test <- scrape_statcast_savant_batter_all("2017-09-04", "2017-09-10")

statline_from_statcast(test)

year swings batted_balls  X1B X2B X3B  HR swing_and_miss swinging_strike_percent    ba
1 2017  13790        10663 1129 352  37 259           3127                   0.227 0.129

obp   slg   ops  woba
1 0.129 0.216 0.345 0.144
```

You can also combine the `statline_from_statcast` function with a loop
to create statlines for multiple players at once.

Example: calculate statlines for batters on contact for all games played
2017-09-04 through 2017-09-10:

``` r
test <- scrape_statcast_savant_batter_all("2017-09-04", "2017-09-10")

output <- data.frame()

for (i in c("Jose Ramirez", "J.D. Martinez", "Francisco Lindor", "Gary Sanchez", "Rhys Hoskins")) {
  reduced_test <- test %>%
    filter(player_name == i)
  x <- statline_from_statcast(reduced_test, base = "contact")
  x$player <- i
  x <- x %>%
    select(player, everything())
  output <- rbind(output, x) %>%
    arrange(desc(woba))
}

print(output, width = Inf)

# A tibble: 5 x 12
            player  year batted_balls   X1B   X2B   X3B    HR    ba   obp   slg   ops  woba
             <chr> <chr>        <dbl> <dbl> <dbl> <dbl> <int> <dbl> <dbl> <dbl> <dbl> <dbl>
1    J.D. Martinez  2017           17     4     1     0     7 0.706 0.706 2.000 2.706 1.092
2     Gary Sanchez  2017           11     3     1     0     2 0.545 0.545 1.182 1.727 0.710
3 Francisco Lindor  2017           27     4     2     1     3 0.370 0.370 0.852 1.222 0.498
4     Rhys Hoskins  2017           14     2     1     0     2 0.357 0.357 0.857 1.214 0.495
5     Jose Ramirez  2017           16     0     0     0     3 0.188 0.188 0.750 0.938 0.370
```

## baseballr 0.3.1 (2016-11-22)

The latest release of the
[`baseballr`](https://billpetti.github.io/baseballr/) includes a
function for acquiring player statistics from the [NCAA’s
website](https://stats.ncaa.org) for baseball teams across the three
major divisions (I, II, III).

The function, `ncaa_scrape`, requires the user to pass values for three
parameters for the function to work:

`school_id`: numerical code used by the NCAA for each school `year`: a
four-digit year `type`: whether to pull data for batters or pitchers

If you want to pull batting statistics for Vanderbilt for the 2013
season, you would use the following:

``` r
> baseballr::ncaa_scrape(736, 2013, "batting") %>%
+     select(year:OBPct)
   year     school   conference division Jersey            Player Yr Pos GP GS    BA OBPct
1  2013 Vanderbilt Southeastern        1     18 Yastrzemski, Mike Sr  OF 66 66 0.312 0.411
2  2013 Vanderbilt Southeastern        1     20   Harrell, Connor Sr  OF 66 66 0.312 0.418
3  2013 Vanderbilt Southeastern        1      3      Conde, Vince So INF 66 65 0.307 0.380
4  2013 Vanderbilt Southeastern        1      6        Kemp, Tony Jr  OF 66 66 0.391 0.471
5  2013 Vanderbilt Southeastern        1     55    Gregor, Conrad Jr  OF 65 65 0.308 0.440
6  2013 Vanderbilt Southeastern        1      9    Turner, Xavier Fr INF 59 51 0.324 0.387
7  2013 Vanderbilt Southeastern        1      5    Navin, Spencer Jr   C 57 56 0.302 0.430
8  2013 Vanderbilt Southeastern        1     51        Lupo, Jack Sr  OF 57 51 0.297 0.352
9  2013 Vanderbilt Southeastern        1      8    Wiseman, Rhett Fr  OF 54 11 0.289 0.360
10 2013 Vanderbilt Southeastern        1     10     Norwood, John So  OF 33  9 0.328 0.388
11 2013 Vanderbilt Southeastern        1     43      Wiel, Zander So INF 33 15 0.305 0.406
12 2013 Vanderbilt Southeastern        1     44     Harvey, Chris So   C 29 13 0.250 0.328
13 2013 Vanderbilt Southeastern        1     42   McKeithan, Joel Jr INF 25 12 0.220 0.267
14 2013 Vanderbilt Southeastern        1     39       Smith, Kyle Fr INF 23  7 0.250 0.455
15 2013 Vanderbilt Southeastern        1     17    Harris, Andrew Sr INF 21  0 0.125 0.222
16 2013 Vanderbilt Southeastern        1      2   Campbell, Tyler Fr INF 12  2 0.312 0.389
17 2013 Vanderbilt Southeastern        1      7   Swanson, Dansby Fr INF 11  4 0.188 0.435
18 2013 Vanderbilt Southeastern        1     25        Luna, D.J. Jr INF  8  0 0.000 0.333
19 2013 Vanderbilt Southeastern        1     23      Cooper, Will So  OF  4  0 1.000 1.000
20 2013 Vanderbilt Southeastern        1      -            Totals  -   -  -  - 0.313 0.407
21 2013 Vanderbilt Southeastern        1      -   Opponent Totals  -   -  -  - 0.220 0.320
```

The same can be done for pitching, just by changing the `type`
parameter:

``` r
> baseballr::ncaa_scrape(736, 2013, "pitching") %>%
+     select(year:ERA)
   year     school   conference division Jersey           Player Yr Pos GP App GS  ERA
1  2013 Vanderbilt Southeastern        1     11     Beede, Tyler So   P 37  17 17 2.32
2  2013 Vanderbilt Southeastern        1     33    Miller, Brian So   P 32  32 NA 1.58
3  2013 Vanderbilt Southeastern        1     35    Ziomek, Kevin Jr   P 32  17 17 2.12
4  2013 Vanderbilt Southeastern        1     15   Fulmer, Carson Fr   P 26  26 NA 2.39
5  2013 Vanderbilt Southeastern        1     39      Smith, Kyle Fr INF 23   1 NA 0.00
6  2013 Vanderbilt Southeastern        1     28    Miller, Jared So   P 22  22 NA 2.31
7  2013 Vanderbilt Southeastern        1     19     Rice, Steven Jr   P 21  21 NA 2.57
8  2013 Vanderbilt Southeastern        1     13  Buehler, Walker Fr   P 16  16  9 3.14
9  2013 Vanderbilt Southeastern        1     22  Pfeifer, Philip So   P 15  15 12 3.68
10 2013 Vanderbilt Southeastern        1     12  Ravenelle, Adam So   P 11  11 NA 3.18
11 2013 Vanderbilt Southeastern        1     40   Pecoraro, T.J. Jr   P 10  10  7 5.97
12 2013 Vanderbilt Southeastern        1     45  Ferguson, Tyler Fr   P  8   8  4 4.21
13 2013 Vanderbilt Southeastern        1     27 Kolinsky, Keenan Jr   P  2   2 NA 0.00
14 2013 Vanderbilt Southeastern        1     24    Wilson, Nevin So   P  1   1 NA 0.00
15 2013 Vanderbilt Southeastern        1      -           Totals  -   -  -  NA NA 2.76
16 2013 Vanderbilt Southeastern        1      -  Opponent Totals  -   -  -  NA NA 6.19
```

Now, the function is dependent on the user knowing the `school_id` used
by the NCAA website. Given that, I’ve included a `school_id_lu` function
so that users can find the `school_id` they need.

Just pass a string to the function and it will return possible matches
based on the school’s name:

``` r
> school_id_lu("Vand")
# A tibble: 4 × 6
      school   conference school_id  year division conference_id
       <chr>        <chr>     <dbl> <dbl>    <dbl>         <dbl>
1 Vanderbilt Southeastern       736  2013        1           911
2 Vanderbilt Southeastern       736  2014        1           911
3 Vanderbilt Southeastern       736  2015        1           911
4 Vanderbilt Southeastern       736  2016        1           911
```

## baseballr 0.2.1 (2016-10-08)

Updates to functions in this release:

`scrape_statcast_savant_batter`  
`scrape_statcast_savant_pitcher`  

New functions in this release:

`code_barrel`  

The research team at Major League Baseball Advanced Media have developed
a way to categorize batted balls that on average having a batting
average over .500 and slugging over 1.500. The specific coding criteria
can be found in comment
[\#2](https://github.com/billpetti/baseballr/issues/2) \[here\]
(<http://tangotiger.com/index.php/site/comments/statcast-lab-barrels#2>).

Now, whenever a user scrapes Statcast data using either the
`scrape_statcast_savant_batter` or `scrape_statcast_savant_pitcher`
functions the results will include a column `barrel`, where if the
batted ball matches the barrel criteria it will code as 1, otherwise 0.

Example:

``` r
> scrape_statcast_savant_batter(start_date = "2016-04-06", end_date = "2016-04-15", batterid = 621043) %>% 
+     filter(type == "X") %>%
+     filter(!is.na(barrel)) %>%
+     select(player_name, game_date, hit_angle, hit_speed, barrel) %>%
+     tail()
[1] "Be patient, this may take a few seconds..."
[1] "Data courtesy of Baseball Savant and MLBAM (baseballsavant.mlb.com)"
     player_name  game_date hit_angle hit_speed barrel
25 Carlos Correa 2016-04-07     31.10    103.33      1
26 Carlos Correa 2016-04-07     27.77     87.25      0
27 Carlos Correa 2016-04-06     29.62    103.97      1
28 Carlos Correa 2016-04-06      0.11    105.20      0
29 Carlos Correa 2016-04-06     23.76    113.55      1
30 Carlos Correa 2016-04-06     -2.18    113.39      0
```

If you already have Statcast data–say, in a database that you’ve been
collecting–I’ve also included a simple function that will take a
dataframe and code whether each row contains a barrel or not. All you
need to do is pass your dataframe to `code_barrel`.

## baseballr 0.2.0 (2016-08-25)

Functions added to this release:

`scrape_statcast_savant_batter`  
`scrape_statcast_savant_pitcher`  
`playerid_lookup`

The two savant functions allow a user to retrieve PITCHf/x and Statcast
data for either a specific batter or pitcher from \[Baseball Savants’
Statcast Search\] (<https://baseballsavant.mlb.com/statcast_search>).
The user needs to provide a start date, end date, and the batter or
pitcher’s MLBAMID.

Example:

``` r
> scrape_statcast_savant_batter(start_date = "2016-04-06", end_date = "2016-04-15", batterid = 621043) %>% 
     filter(type == "X") %>%
     select(3,7,54:56) %>%
     tail()
[1] "Be patient, this may take a few seconds..."
[1] "Data courtesy of Baseball Savant and MLBAM  (baseballsavant.mlb.com)"     
    game_date   player_name hit_distance_sc hit_speed hit_angle
26 2016-04-07 Carlos Correa             385    103.33     31.10
27 2016-04-07 Carlos Correa             288     87.25     27.77
28 2016-04-06 Carlos Correa             392    103.97     29.62
29 2016-04-06 Carlos Correa             189    105.20      0.11
30 2016-04-06 Carlos Correa             462    113.55     23.76
31 2016-04-06 Carlos Correa             228    113.39     -2.18
```

Since the savant functions require users to pass a valid MLBAMID, a
lookup function is included that leverages the Chadwick public register.
Users provide a text string and only those players with that string
present in their last name will be returned.

Here is an example where the user is looking for players with the last
name “Seager”:

``` r
> playerid_lookup("Seager")
[1] "Be patient, this may take a few seconds..."
[1] "Data courtesy of the Chadwick Bureau Register (https://github.com/chadwickbureau/register)"
  first_name last_name  given_name name_suffix nick_name birth_year mlb_played_first mlbam_id retrosheet_id  bbref_id fangraphs_id
1        Ben    Seager         Ben                               NA               NA       NA                                   NA
2      Corey    Seager  Corey Drew                             1994             2015   608369      seagc001 seageco01        13624
3     Justin    Seager Justin Ryan                             1992               NA   643529                                   NA
4       Kyle    Seager  Kyle Duerr                             1987             2011   572122      seagk001 seageky01         9785
```

## baseballr 0.1.4 (2016-05-24)

Functions added to this release:

`pitcher_boxscore`: This function allows a user to retrieve a boxscore
of pitcher statistics for any game played in the PITCHf/x era
(2008-current). The function takes a boxscore.xml url as it’s only
argument and returns boxscore data for both the home and away pitchers.

Example:

``` r
> pitcher_boxscore("http://gd2.mlb.com/components/game/mlb/year_2016/month_05/day_21/gid_2016_05_21_milmlb_nynmlb_1/boxscore.xml") %>% select(id:so)
Source: local data frame [9 x 10]

      id      name name_display_first_last   pos   out    bf    er     r     h    so
   (chr)     (chr)                   (chr) (chr) (chr) (chr) (chr) (chr) (chr) (chr)
1 605200    Davies             Zach Davies     P    16    22     4     4     5     5
2 430641     Boyer            Blaine Boyer     P     2     4     0     0     2     0
3 448614 Torres, C           Carlos Torres     P     3     4     0     0     0     1
4 592804 Thornburg         Tyler Thornburg     P     3     3     0     0     0     1
5 518468    Blazek          Michael Blazek     P     1     5     1     1     2     0
6 594798    deGrom            Jacob deGrom     P    15    23     4     4     5     7
7 570663    Robles           Hansel Robles     P     6     7     0     0     0     3
8 592665   Reed, A            Addison Reed     P     3     5     0     0     1     2
9 544727   Familia          Jeurys Familia     P     3     4     0     0     1     1
```

`batter_boxscore`: This function does the same thing as
`pitcher_boxscore`, but for batters.

Example:

``` r
> batter_boxscore("http://gd2.mlb.com/components/game/mlb/year_2016/month_05/day_21/gid_2016_05_21_milmlb_nynmlb_1/boxscore.xml") %>% select(id:bb)
Source: local data frame [29 x 10]

       id        name name_display_first_last   pos    bo    ab    po     r     a    bb
    (chr)       (chr)                   (chr) (chr) (chr) (chr) (chr) (chr) (chr) (chr)
1  542340      Villar         Jonathan Villar    SS   100     5     1     0     0     0
2  571697     Gennett         Scooter Gennett    2B   200     4     2     0     3     1
3  518960      Lucroy         Jonathan Lucroy     C   300     5     8     0     1     0
4  474892      Carter            Chris Carter    1B   400     4    10     0     2     0
5  543590 Nieuwenhuis        Kirk Nieuwenhuis    CF   500     4     0     0     0     0
6  431094     Hill, A              Aaron Hill    3B   600     1     1     2     4     3
7  502100     Presley            Alex Presley    LF   700     3     0     1     0     1
8  570717   Flores, R            Ramon Flores    RF   800     3     2     1     0     0
9  605200      Davies             Zach Davies     P   900     2     1     0     1     0
10 430641       Boyer            Blaine Boyer     P   901     0     0     0     0     0
```

## baseballr 0.1.3 (2016-03-25)

Functions added to this release:

`edge_code`: This function allows a user to pass their own dataframe and
have individual pitches coded according to the scheme provided by Edge%.
The dataframe must contain at least three columns of data: `b_height`,
`stand`, `px`, and `pz`.

Example (based on data from “2015-04-05”):

``` r
> edge_code(df) %>% .[, c(6:7, 27:28, 82)] %>% head(10)
   stand b_height     px    pz    location
1      L      6-3  0.416 2.963 Inside Edge
2      L      6-3 -0.191 2.347       Heart
3      L      6-3 -0.518 3.284  Upper Edge
4      L      6-3 -0.641 1.221 Out of Zone
5      L      6-3 -1.821 2.083 Out of Zone
6      L      6-3  0.627 2.397 Inside Edge
7      L      6-5 -1.088 1.610 Out of Zone
8      L      6-5 -0.257 2.047  Lower Edge
9      L      6-5     NA    NA        <NA>
10     L      6-3 -1.539 1.525 Out of Zone
```

Functions updated for this release:

`standings_on_date_bref`: Updated this function to allow for records to
be returned for the given date or from that date forward. Also, users
can input a full date string instead of three separate arguments for the
day, month, and year. Users can also choose to pull records for the AL
and NL overall, not just for a given division.

Example:

``` r
> standings_on_date_bref("2015-08-01", "NL East", from = FALSE)
$`NL East`
   Tm  W  L  W-L%   GB  RS  RA pythW-L%
1 WSN 54 48 0.529   -- 422 391    0.535
2 NYM 54 50 0.519  1.0 368 373    0.494
3 ATL 46 58 0.442  9.0 379 449    0.423
4 MIA 42 62 0.404 13.0 370 408    0.455
5 PHI 41 64 0.390 14.5 386 511    0.374

> standings_on_date_bref("2015-08-01", "NL East", from = TRUE)
$`NL East`
   Tm  W  L  W-L%   GB  RS  RA pythW-L%
1 NYM 36 22 0.621   -- 315 240    0.622
2 MIA 29 29 0.500  7.0 243 270    0.452
3 WSN 29 31 0.483  8.0 281 244    0.564
4 PHI 22 35 0.386 13.5 240 298    0.402
5 ATL 21 37 0.362 15.0 194 311    0.297
```

## baseballr 0.1.2 (2016-03-07)

Functions added to this release:

`edge_scrape_split()`: This function builds of off `edge_scrape()` and
adds the ability to view the data split by batter and pitcher
handedness. As with `edge_scrape()`, the function returns a tibble
grouped by either pitchers or batters and the percentage of pitches in
each of the various Edge zones, but adds in handedness.

Example (Edge% splits by batters with handedness):

``` r
> edge_scrape_split("2015-04-05", "2015-04-05", "batter") %>% .[,c(1:5,9:14)]

       batter_name batter p_throws stand All_pitches Upper_Edge Lower_Edge Inside_Edge Outside_Edge Heart Out_of_Zone
             (chr)  (dbl)    (chr) (chr)       (int)      (dbl)      (dbl)       (dbl)        (dbl) (dbl)       (dbl)
1    Matt Holliday 407812        L     R          11      0.000      0.182       0.000        0.182 0.182       0.455
2    Matt Holliday 407812        R     R          10      0.000      0.000       0.000        0.200 0.300       0.500
3       David Ross 424325        R     R           8      0.000      0.000       0.000        0.125 0.625       0.250
4   Jhonny Peralta 425509        L     R           9      0.000      0.111       0.444        0.000 0.111       0.333
5   Jhonny Peralta 425509        R     R           6      0.167      0.000       0.000        0.167 0.167       0.500
6  Adam Wainwright 425794        L     R           8      0.000      0.125       0.000        0.000 0.125       0.750
7  Adam Wainwright 425794        R     R           3      0.000      0.000       0.000        0.333 0.667       0.000
8    Yadier Molina 425877        L     R          13      0.077      0.077       0.000        0.000 0.077       0.769
9    Yadier Molina 425877        R     R           7      0.143      0.000       0.143        0.143 0.143       0.429
10    Jonathan Jay 445055        L     L           9      0.000      0.000       0.222        0.000 0.556       0.222
..             ...    ...      ...   ...         ...        ...        ...         ...          ...   ...         ...
```

## baseballr 0.1.0 (2016-03-01)

Functions added to this release:

[`fip_plus()`](https://billpetti.github.io/baseballr/reference/fip_plus.md):
This function mimics the functionality in the
[`woba_plus()`](https://billpetti.github.io/baseballr/reference/woba_plus.md)
function, except that the unit of analysis is pitchers. The function
will generate Fielding Indepedent Pitching (FIP) for each pitcher in the
data set that is passed to the function, along with wOBA against and
wOBA against on contact.

Example:

``` r
> daily_pitcher_bref("2015-04-05", "2015-04-30") %>% fip_plus() %>% select(season, Name, IP, ERA, SO, uBB, HBP, HR, FIP, wOBA_against, wOBA_CON_against) %>% arrange(desc(IP)) %>% head(10)
   season            Name   IP  ERA SO uBB HBP HR  FIP wOBA_against wOBA_CON_against
1    2015    Johnny Cueto 37.0 1.95 38   4   2  3 2.62        0.210            0.276
2    2015  Dallas Keuchel 37.0 0.73 22  11   0  0 2.84        0.169            0.151
3    2015      Sonny Gray 36.1 1.98 25   6   1  1 2.69        0.218            0.239
4    2015      Mike Leake 35.2 3.03 25   7   0  5 4.16        0.240            0.281
5    2015 Felix Hernandez 34.2 1.82 36   6   3  1 2.20        0.225            0.272
6    2015    Corey Kluber 34.0 4.24 36   5   2  2 2.40        0.295            0.391
7    2015   Jake Odorizzi 33.2 2.41 26   8   1  0 2.38        0.213            0.228
8    2015 Josh Collmenter 32.2 2.76 16   3   0  1 2.82        0.290            0.330
9    2015   Bartolo Colon 32.2 3.31 25   1   0  4 3.29        0.280            0.357
10   2015    Zack Greinke 32.2 1.93 27   7   1  2 3.01        0.240            0.274
```

`edge_scrape()`: This function allows the user to scrape PITCHf/x data
from the GameDay application using Carson Sievert’s
[pitchRx](https://github.com/cpsievert/pitchRx) package and to calculate
metrics associated with
[Edge%](https://billpetti.shinyapps.io/edge_shiny/). The function
returns a data.frame grouped by either pitchers or batters and the
percentage of pitches in each of the various Edge zones.

Example (pitchers):

``` r
> edge_scrape("2015-04-06", "2015-04-07", "pitcher") %>% .[, c(1:3,7:12)] %>% head(10)
     pitcher_name pitcher All_pitches Upper_Edge Lower_Edge Inside_Edge Outside_Edge Heart Out_of_Zone
            (chr)   (dbl)       (int)      (dbl)      (dbl)       (dbl)        (dbl) (dbl)       (dbl)
1   Bartolo Colon  112526          86      0.035      0.081       0.058        0.151 0.209       0.465
2  LaTroy Hawkins  115629          12      0.000      0.333       0.000        0.000 0.083       0.583
3      Joe Nathan  150274           4      0.000      0.000       0.000        0.000 0.000       1.000
4   Buddy Carlyle  234194           9      0.000      0.222       0.000        0.000 0.333       0.444
5    Jason Grilli  276351          14      0.000      0.000       0.214        0.000 0.286       0.500
6     Kevin Gregg  276514          17      0.000      0.000       0.118        0.176 0.235       0.471
7  Joaquin Benoit  276542          19      0.053      0.053       0.105        0.000 0.158       0.632
8  Ryan Vogelsong  285064          99      0.010      0.051       0.141        0.061 0.182       0.556
9  Jeremy Affeldt  346793           5      0.000      0.000       0.200        0.000 0.000       0.800
10  Grant Balfour  346797          21      0.095      0.000       0.000        0.048 0.333       0.524
```

Example (batters):

``` r
> edge_scrape("2015-04-06", "2015-04-07", "batter") %>% .[, c(1:3,7:12)] %>% head(10)
       batter_name batter All_pitches Upper_Edge Lower_Edge Inside_Edge Outside_Edge Heart Out_of_Zone
             (chr)  (dbl)       (int)      (dbl)      (dbl)       (dbl)        (dbl) (dbl)       (dbl)
1    Bartolo Colon 112526           7      0.000      0.000       0.429        0.000 0.143       0.429
2     Torii Hunter 116338          19      0.000      0.105       0.105        0.105 0.000       0.684
3      David Ortiz 120074          18      0.056      0.000       0.111        0.056 0.222       0.556
4   Alex Rodriguez 121347          17      0.000      0.000       0.353        0.000 0.118       0.529
5   Aramis Ramirez 133380          23      0.000      0.087       0.261        0.000 0.261       0.391
6    Adrian Beltre 134181          26      0.000      0.038       0.154        0.115 0.231       0.462
7   Carlos Beltran 136860          22      0.136      0.045       0.136        0.000 0.136       0.545
8  Michael Cuddyer 150212          14      0.000      0.214       0.214        0.000 0.214       0.357
9    Jimmy Rollins 276519          41      0.024      0.122       0.049        0.049 0.220       0.537
10  Ryan Vogelsong 285064          10      0.000      0.200       0.300        0.000 0.200       0.300
```
