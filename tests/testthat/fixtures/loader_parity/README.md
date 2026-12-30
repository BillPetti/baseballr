# Release-loader parity fixture

`sdvpy_loader_schemas.json` is the oracle for `test-load_parity_sdvpy.R`. It holds sportsdataverse-py's output for
every release loader the two packages share, called on the live sportsdataverse-data releases for one pinned
season (or the season-less file): the row count, each column's name and polars dtype in order, and a per-column
value fingerprint (null count; the sum of a numeric or boolean column; the distinct non-null values of a string
column). Nothing in it is synthetic.

The live test checks columns, order and types for every table. For a past season it also checks the row count and
every fingerprint (to 1e-9). The sdv-reference-data tables (groups, team aliases, park dimensions and outlines) are republished
in place as they are curated, so for those only the columns and types are pinned. In CI the live checks run on
Linux only (they download about 100 MB).

It was written by `data-raw/parity_loader_schemas.py`, from a GitHub checkout of baseballr (`data-raw/` is not in
the CRAN package):

```sh
export SDV_PY_ROOT=<sportsdataverse-py checkout>
uv run --project "$SDV_PY_ROOT" python data-raw/parity_loader_schemas.py
```

Captured 2026-12-27 from sportsdataverse-py `09164be7387` (the head of its #2135; the commit and date are in the file).
Pinned seasons: 2020 for the per-season MLB tables (the short season, so the smallest files) and 2024 for the NCAA
tables and the team-group tables. Since the capture of 2026-12-22, the first entry to change was
`load_ncaa_baseball_pbp`: its release was rebuilt on 2026-12-23 (US Eastern) with a corrected reading of the play
text, so batter names, fielders, outs and the columns built from them moved; same rows and columns.

Two more entries gained a last column on 2026-12-24, when those releases were rebuilt: `game_type` in `load_mlb_pbp` and
`is_placeholder` in `load_mlb_pitches`. Their rows and other columns are the same.

`load_mlb_pitches` then gained the three `abs_challenge_*` columns, before `is_placeholder`. That entry was recorded from
the rebuilt 2020 parquet file of baseballr-data #43, before its upload, with `_fingerprint()` from the script below. The
three columns are all missing in 2020: challenges start in 2026.

The `mlb_fielding_models` files of 2015 to 2026 were rebuilt on 2026-12-25 with catcher framing centered on the
league. The rebuild moved the 2020 `oaa` of `load_mlb_oaa` and `load_mlb_oaa_direction`, and the `framing_runs` and
`strikes_gained` of `load_mlb_catcher_framing`; same rows and columns.

The capture of 2026-12-27 added `load_mlb_park_outlines` and changed one other entry: `load_mlb_park_dimensions`, whose
table was republished on 2026-12-26 (US Eastern) with corrected distances for Kauffman Stadium, Comerica Park and
Citizens Bank Park, directions for Target Field and Truist Park, and the location of Sutter Health Park.

`load_mlb_wpa` was recorded again later on 2026-12-27, from sportsdataverse-py `2649d93fbb8`: baseballr-data #52 added
the postseason to `mlb_wpa`, so the 2020 file went from 66,647 rows and 898 games to 70,667 rows and 951 games; same columns.

`load_mlb_we_table` and `load_mlb_leverage_index` were recorded again the same day, from sportsdataverse-py `613899da`:
baseballr-data #53 rebuilt both tables with `scheduled_innings` and with extra innings kept apart from the 9th, so each
2020 file went from 4,403 rows to 6,397.

`load_ncaa_baseball_player_stats` was recorded again on 2026-12-30: the release was republished with the teams' own
`team_id` and new `team` and `player_id` columns, so the 2024 file went from 59 columns to 61. The other 58 columns
have the same null and distinct counts as before, and the same 490,895 rows.

| Loaders | Release tags | What baseballr reads |
|---|---|---|
| `load_mlb_{expected_stats,expected_hr,batter_projection,stuff_plus,command_plus,xera,oaa,oaa_direction,catcher_framing,re24_matrix,we_table,wpa,leverage_index}` | `mlb_{hitting,pitching,fielding}_models`, `mlb_game_state` | `.rds` |
| `load_mlb_{pbp,pitches,runners,schedule,statcast}` | `mlb_pbp`, `mlb_pitches`, `mlb_runners`, `mlb_schedules`, `mlb_statcast` | `.rds` |
| `load_ncaa_baseball_{pbp,schedule,games,linescore,player_stats,rosters,situational_stats,team_stats}` | `ncaa_baseball_*` | `.rds` |
| `load_{mlb,ncaa_baseball}_{groups,group_seasons,group_aliases,team_group_seasons}`, `load_mlb_team_aliases`, `load_mlb_park_dimensions`, `load_mlb_park_outlines` | `mlb_groups`, `ncaa_baseball_groups`, `mlb_parks` | `.csv` with fixed column classes |

sportsdataverse-py reads the `.parquet` of the same release and season, so the live test checks both the files and the loaders.
The test maps polars dtypes to R types (`Int*`/`UInt*` to integer, `Float*` to double, `String` to character,
`Boolean` to logical, `Date` to Date, `List(...)` to list). The csv-read tables are also checked offline, from baseballr's column
classes alone.

`load_ncaa_baseball_teams` is compared in its `seasons` mode, which reads the per-season `ncaa_baseball_teams`
release; its default (`seasons = NULL`) is the legacy all-years lookup, which sportsdataverse-py has no twin for.

Re-record when a release's schema changes on purpose, and check the diff: a changed row count for a past season
means the release was rebuilt.
