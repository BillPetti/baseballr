## Release summary

This is a minor release, 2.0.0 -> 2.1.0. No exported function is removed or
renamed.

* **Fixes the R-devel NOTE** on the CRAN check page, "Base package in
  Suggests/Enhances imported in NAMESPACE: 'stats'": `stats` moves from
  `Suggests` to `Imports`.

* **New loaders (28).** All read public GitHub release assets.
  - League, division and conference memberships by season:
    `load_mlb_groups()`, `load_mlb_group_seasons()`,
    `load_mlb_group_aliases()`, `load_mlb_team_group_seasons()` and their
    four `load_ncaa_baseball_*()` twins.
  - MLB: `load_mlb_park_dimensions()`, `load_mlb_park_outlines()`,
    `load_mlb_team_aliases()`, `load_mlb_pbp()`, `load_mlb_pitches()`, `load_mlb_runners()`,
    `load_mlb_schedule()`, `load_mlb_statcast()`,
    `load_mlb_leverage_index()` and `load_mlb_oaa_direction()`.
  - NCAA baseball box scores, line scores and rosters:
    `load_ncaa_baseball_games()`, `load_ncaa_baseball_linescore()`,
    `load_ncaa_baseball_player_stats()`,
    `load_ncaa_baseball_situational_stats()`,
    `load_ncaa_baseball_team_stats()` and `load_ncaa_baseball_rosters()`.
  - `load_lahman()`: the tables of the Lahman Baseball Database. The data is
    downloaded, not bundled; its own license (CC BY-SA 3.0) is in the help page.
  - `load_mlb_team_ids()`: team ids by season, adapted from the Lahman teams
    table when it is called, under the same license.
  - `load_mlb_retrosheet()`: Retrosheet tables, downloaded, not bundled.
    Retrosheet's required notice is in the help page.
  - `load_mlb_savant_leaderboard()`: Baseball Savant leaderboards by season.
  - `load_ncaa_baseball_teams()` gains a `seasons` argument; its default
    (`seasons = NULL`) returns the same all-years lookup as before.

* **New argument.** The eight MLB model-table loaders gain
  `season_type = "regular"` (default) or `"postseason"`; the MLB model-table
  and release loaders now error on unused `...` arguments instead of
  ignoring them.

* **New function.** `statcast_spin_direction_comparison()`: the spin directions
  of two pitches compared for each pitcher, from a public release asset.

* **New function.** `mlb_game_story()`: how the winner won an MLB game, in
  runs (starters' and bullpens' runs saved, the decisive plate appearance,
  runs by inning, largest unanswered runs and top players by WPA), from the
  public play-by-play and schedule release assets.

* **Behavior changes users may notice.**
  - `run_expectancy_code()` leaves `next_avg_re` (and so `change_re` and
    `re24`) `NA` when the next base-out state has no row in the
    run-expectancy table; it scored that state 0. An event with no next state
    in its half-inning still scores 0, and `linear_weights_savant()` leaves
    the `NA` events out of its means. It also counts the runs that score on a
    half-inning's last play, which raises run expectancies by about 0.01.
  - `mlb_pbp()` and `mlb_pbp_diff()` fill `last.pitch.of.ab` for every at-bat
    that has a pitch; about one at-bat in five was `NA`. `mlb_pbp_diff()` keeps
    each event and base runner in its own at-bat, in order, and returns the
    count before the pitch, as documented.
  - Warnings raised while a wrapper parses are now passed on as a
    `baseballr_warning` that names the function, and the function still
    returns its data. 29 wrappers used to drop these warnings with no
    message, so users now see warnings they did not see before. They can be
    quieted with `suppressWarnings(classes = "baseballr_warning")`.
  - An HTTP error seen by the MLB Stats API or FanGraphs request helpers, or
    by the status check the ESPN and NCAA wrappers use, now raises a
    `baseballr_http_error` naming the status, host and path. Before, the MLB
    Stats API and FanGraphs helpers parsed the error body as if it were data.
  - `espn_mlb_team_injuries()` now reads ESPN's core API, because the site
    route answers an empty object or HTTP 500 for every team. Its columns
    change: `date` is now an ISO 8601 timestamp, `injury_id` and `detail` are
    new, and `type`, `side` and `returns_at` now hold data (they were always
    `NA`).
  - `load_umpire_ids()` reads a maintained release instead of a file last
    updated on 2022-09-07. Its five columns keep their names, types and codes,
    with `season` and `game_type` added. It now includes the postseason and no
    longer includes spring training, exhibition and All-Star games. When
    nothing can be read it warns and returns no rows, where it returned `NULL`.
  - `chadwick_player_lu()` raises an error when no register file downloads
    (it returned an empty frame).
  - stats.ncaa.org now sends its data pages to a Terms and Conditions page
    that a visitor must agree to. The package does not accept those terms on
    the user's behalf: a request that lands there raises a
    `baseballr_ncaa_terms_error`, which `ncaa_team_player_stats()` passes on
    (it returned an empty frame with a warning that blamed bot protection,
    #442) and the other NCAA scrapers print as a message.

* **Bug fixes.**
  - Wrappers that handled warnings with `tryCatch(warning = )` returned an
    empty result whenever a harmless warning was raised while parsing. The 124
    affected calls (ESPN wrappers, `bref_daily_batter()`, `fg_projections()`)
    now report the warning and keep the result.
  - 107 error handlers now include the underlying error instead of only
    "Invalid arguments provided".
  - `ncaa_pbp()`, `ncaa_roster()` and `ncaa_schedule_info()` return `NULL`
    with a message when the request fails, instead of erroring with "object
    not found".
  - `statcast_search()` and its variants keep a one-row result (such as a
    single-pitch query) instead of warning "No valid data found", and the
    `end_date` fallback to today now works.
  - `statcast_search_minors()` returned MLB pitches instead of minor-league
    pitches; it now sends `minors=true`.
  - `espn_mlb_betting()` keeps the against-the-spread table for a completed
    game instead of erroring on ESPN's empty `pickcenter`.
  - `load_ncaa_baseball_pbp(seasons = TRUE)` starts at 2012 and
    `load_ncaa_baseball_schedule(seasons = TRUE)` at 2011, the first seasons
    published.
  - `mlb_standings()` accepts a vector `league_id` as documented.
  - `ggspraychart()` and `statline_from_statcast()` no longer raise
    deprecation warnings from ggplot2 (`aes_string()`, `..level..`,
    `guide = FALSE`) and tidyselect (`.data$` inside `vars()`).
  - `espn_mlb_injuries()` returns one row per injury. ESPN groups the
    league-wide response by team and the parser read each team as one
    injury, so it returned one all-`NA` row per team; its columns now match
    `espn_mlb_team_injuries()`, plus `season`.
  - `ncaa_team_player_stats()` raises an error naming the cause when it
    cannot resolve a team's season-team id, instead of returning an empty
    frame (#442).
  - ESPN game-team roster, team leaders and conferences parsers updated for
    ESPN's current responses; `edge_code()` accepts Statcast columns.
  - Release-dataset loaders and `chadwick_player_lu()` raise the download
    timeout to at least 150 s and retry a failed download twice; a file that
    still fails is named in a warning. A release `.rds` whose columns come
    back shorter than its rows (one holding arrow vectors, read without the
    arrow package) is left out with one warning naming the file, instead of
    being returned as an empty frame.
  - Five FanGraphs leaderboard functions send a range of seasons in the right
    order, `run_expectancy_code()` marks the last pitch of each game and
    half-inning correctly, and `edge_code()` reads heights such as `6' 2"`.
  - `tail()` works on returned tibbles: their class vector no longer lists
    `data.table`.
  - ESPN play-by-play gives the away team its own record and keeps all five
    listed athletes; `espn_mlb_wp()` returns an empty data frame instead of a
    raw list when a game has no win probability; `season_type` is matched in
    any case; the coach, venue and season catalogs return ids again.
  - The ESPN player game log, splits, overview, season statistics, statistics
    log and award functions, the team roster and schedule, and the game odds,
    officials and broadcasts return values where they returned blank columns.
    Splits, season statistics and the statistics log have new column names,
    listed in `NEWS.md`; the event logs return the whole season.

* **Documentation.** Examples on 45 ESPN help pages use ids ESPN still
  serves. 47 ESPN help pages and `mlb_player_game_stats_current()` gain an
  "Endpoint status" section, because their route answers an error or nothing
  for every id tried. The ESPN functions still return the documented empty
  frame; `mlb_player_game_stats_current()` returns `NULL`.

* **Dependencies.** `httr2 (>= 1.1.0)` (was `>= 1.0.0`; `url_modify_query()`
  first appeared in 1.1.0). `Rcpp` and `RcppParallel` are dropped from
  `Imports` (the package has no compiled code and used neither). The unused
  `furrr`, `ggrepel`, `RSQLite`, `stringi` and `usethis` are dropped from
  `Suggests`; `bit64` (for `mlb_game_story()`) and `arrow` (so a release
  `.rds` written with arrow vectors can still be read) are added to it, and
  `testthat` gains `(>= 3.1.7)` for `local_mocked_bindings()`.

Examples that contact remote services are wrapped in `\donttest{}` and fail
gracefully. The NCAA examples need an optional headless-browser fallback, so
they are shown in each function's `Details` rather than run. Tests that contact
remote services, and the offline tests that replay recorded responses, skip on
CRAN. The tests that run on CRAN use mocked reads and no network: they check
the download-retry logic and the `.rds` column check, the warning wrapper,
the `statcast_search()` `end_date` fallback and `chadwick_path()`.

## Test environments

* R-hub v2 run 46390232424 (2026-11-30) on bc9d5ba4, which differs from the
  submitted commit only in this file and in the `skip_on_cran()` added to
  the `mlb_game_story()` tests: linux, macos and windows, all
  R-devel, all `Status: OK`. Tests on each: 0 failures, 0 warnings, 323
  skips, 461 passes.
* GitHub Actions R-CMD-check, `R CMD check --as-cran --no-manual` with
  `_R_CHECK_CRAN_INCOMING_=false`:
  - push run 46377692811 (2026-11-30) on bc9d5ba4: macos-latest (release),
    ubuntu-latest (release). Both OK.
  - weekly run 46071066759 (2026-11-27) on 7ee796fd: macos-latest
    (release), windows-latest (release), ubuntu-latest (devel),
    ubuntu-latest (release). All OK. Later commits change R code (#442,
    #451, #452, #453), so this run does not cover the release commit; the
    R-hub run above does.
* local: an earlier `R CMD check --as-cran` (R 4.6.0, Windows 10 x64) ran on
  the prep branch before #444 and does not cover the release commit.
* win-builder: not used (unreachable since 2026-11-24).

Local `R CMD check --as-cran` (R 4.6.0) will be re-run on the final commit at
submission.

## R CMD check results

R-hub on bc9d5ba4 (all three jobs above):

0 errors | 0 warnings | 0 notes

## revdepcheck results

There are no reverse dependencies on CRAN
(`tools::package_dependencies("baseballr", reverse = TRUE, which = "most")`,
2026-11-29).
