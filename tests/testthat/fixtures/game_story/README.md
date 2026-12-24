# Game story parity fixture

Inputs and oracle for `test-mlb_game_story.R`, written by `data-raw/parity_game_story_oracle.py` (see its
docstring for the run command) into one file, `game_story.rds`:
`list(inputs = list(pbp, schedule, wpa, re24), oracle = list(summary, edges, moment, periods, runs, performers))`.
The inputs are real released games read with sportsdataverse-py's loaders (`load_mlb_pbp`, `load_mlb_schedule`,
`load_mlb_wpa`, `load_mlb_re24_matrix`: the sportsdataverse-data releases baseballr reads), projected to the
columns `mlb_game_story()` reads, with a `case` column (`re24`, the 2023 and 2024 matrices, is shared by every
case); the oracle is sportsdataverse-py's `mlb_game_story()` output on the same inputs, one frame each.

| Games | Why |
|---|---|
| 744802 (2024, 10 innings) | extra innings keep their number |
| 744795 (2024, road win), 744797 (2024, home win) | the two ways a game ends: the home side skipping the bottom of the 9th or not |
| 716356 (2023, 11 innings) | the automatic runner scores on the first PA of the 10th and of the 11th, so no base shows him after it |
| 748542 (2023 World Series, 11 innings) | no automatic runner: its extra halves open empty; the wpa release has no postseason games, so its moment is the deciding score |

Cases: `as_released`; `null_game_key` (three pbp rows without a `game_pk`, the 748542 schedule row without one,
one wpa row without a `game_id`); `no_wpa` (`wpa` null); `tie` (744795's finals both set to the home score) and
`pbp_twice` (716356's pbp and schedule rows passed twice). The test also checks that `re24` without the 2023
matrix, or without the `1__` / 0 outs state, aborts (sportsdataverse-py raises on both; the generator checks it).

The `wpa` input is the release as it was before December 2026: each value keyed to the next `at_bat_index`, the last
one on a closing row. The tests of that older layout read it, so a re-capture from today's releases must keep it as a
case of its own.

Inputs captured 2026-11-30 from sportsdataverse-py 1d406cafb81; oracle refreshed on those inputs 2026-12-24 from
8b5d92890c9 with `GAME_STORY_STORED_INPUTS=1`, which adds `summary.pbp_partial` and changes nothing else (the generator
prints the commit and the date).
