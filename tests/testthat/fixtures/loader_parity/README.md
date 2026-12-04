# Release-loader parity fixture

`sdvpy_loader_schemas.json` is the oracle for `test-load_parity_sdvpy.R`. It holds sportsdataverse-py's output for
every release loader the two packages share, called on the live sportsdataverse-data releases for one pinned
season (or the season-less file): the row count, each column's name and polars dtype in order, and a per-column
value fingerprint (null count; the sum of a numeric or boolean column; the distinct non-null values of a string
column). Nothing in it is synthetic.

The live test checks columns, order and types for every table. For a past season it also checks the row count and
every fingerprint (to 1e-9). The sdv-reference-data tables (groups, team aliases, park dimensions) are republished
in place as they are curated, so for those only the columns and types are pinned. In CI the live checks run on
Linux only (they download about 100 MB).

It was written by `data-raw/parity_loader_schemas.py`, from a GitHub checkout of baseballr (`data-raw/` is not in
the CRAN package):

```sh
export SDV_PY_ROOT=<sportsdataverse-py checkout>
uv run --project "$SDV_PY_ROOT" python data-raw/parity_loader_schemas.py
```

Captured 2026-11-30 from sportsdataverse-py `5e2fc0cb5ad` (origin/main, exported with `git archive` and run with
`SDV_PY_COMMIT=5e2fc0cb5ad`; the commit and date are in the file). Pinned seasons: 2020 for the per-season MLB
tables (the short season, so the smallest files), 2024 for the NCAA tables and the team-group tables.

| Loaders | Release tags | What baseballr reads |
|---|---|---|
| `load_mlb_{expected_stats,expected_hr,batter_projection,stuff_plus,command_plus,xera,oaa,catcher_framing,re24_matrix,we_table,wpa,leverage_index}` | `mlb_{hitting,pitching,fielding}_models`, `mlb_game_state` | `.rds` |
| `load_mlb_{pbp,pitches,runners,schedule,statcast}` | `mlb_pbp`, `mlb_pitches`, `mlb_runners`, `mlb_schedules`, `mlb_statcast` | `.rds` |
| `load_ncaa_baseball_{pbp,schedule,games,linescore,player_stats,rosters,situational_stats,team_stats}` | `ncaa_baseball_*` | `.rds` |
| `load_{mlb,ncaa_baseball}_{groups,group_seasons,group_aliases,team_group_seasons}`, `load_mlb_team_aliases`, `load_mlb_park_dimensions` | `mlb_groups`, `ncaa_baseball_groups`, `mlb_parks` | `.csv` with fixed column classes |

sportsdataverse-py reads the `.parquet` of the same release and season, so the live test checks both the files and the loaders.
The test maps polars dtypes to R types (`Int*`/`UInt*` to integer, `Float*` to double, `String` to character,
`Boolean` to logical, `List(...)` to list). The csv-read tables are also checked offline, from baseballr's column
classes alone.

Known differences, pinned in the test so it fails once they change:

- `load_mlb_expected_stats`: the 2015-2025 `.parquet` files were rewritten on 2026-10-11 without `woba` and `ba`,
  but the `.rds` and `.csv` (2026-09-03) still carry them, so baseballr returns two more columns.
- `load_mlb_expected_stats`, `load_mlb_expected_hr`, `load_mlb_batter_projection`: the `.rds` and `.parquet` of the
  same season disagree in values (2020 expected_stats `pa` sums to 95,377 in the `.rds`, 336,648 in the `.parquet`).
  The test pins exactly which columns differ (expected_stats `pa`, `ab`, `xwoba`, `xba`, `xslg`; expected_hr
  `xhr_park_adj`; batter_projection `proj_pa`, `proj_xwoba`).
- Every `ncaa_baseball_*` `.rds` (rebuilt 2026-11-26/27) stores its string columns as serialized arrow ALTREP
  vectors (`arrow::array_large_string_vector`), because baseballr-data writes it with
  `saveRDS(as.data.frame(arrow::read_parquet(...)))`. Without the arrow package `readRDS()` returns those columns
  zero-length, so the NCAA cases are skipped when arrow is not installed (as in CI) until the files are
  republished without ALTREP.

`load_ncaa_baseball_teams` is compared in its `seasons` mode, which reads the per-season `ncaa_baseball_teams`
release; its default (`seasons = NULL`) is the legacy all-years lookup, which sportsdataverse-py has no twin for.

`load_mlb_oaa_direction` has no sportsdataverse-py twin yet, so it is not in the fixture.

Re-record when a release's schema changes on purpose, and check the diff: a changed row count for a past season
means the release was rebuilt.
