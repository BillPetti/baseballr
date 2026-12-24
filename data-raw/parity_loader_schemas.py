"""Re-capture baseballr's release-loader parity fixture from sdv-py.

For every release loader baseballr shares with sdv-py, this calls the sdv-py loader for one pinned season (or the
season-less file) and records what it returned: the row count, each column's name and polars dtype in order, and a
per-column value fingerprint (``nulls``, the null count; ``sum``, the sum of a numeric or boolean column;
``n_unique``, the distinct non-null values of a string column). sdv-py reads the ``.parquet`` asset of a release;
baseballr reads the ``.rds`` (or the ``.csv`` for the sdv-reference-data tables) of the same release and season, so
the fixture pins what the two files must agree on. ``test-load_parity_sdvpy.R`` loads the same season with the
baseballr loader and checks the column names and order, each column's R type against the dtype here, the row count
and the fingerprints.

Writes ``tests/testthat/fixtures/loader_parity/sdvpy_loader_schemas.json``: ``{"sdvpy_commit", "recorded_at",
"loaders": [{"r", "py", "season", "n_rows", "columns": [[name, dtype], ...], "values": {name: {...}}}]}``.
``season`` is ``null`` for a season-less file. Nothing is synthetic: every entry is the output of the sdv-py loader
on the live release.

Run: ``export SDV_PY_ROOT=<sdv-py checkout>; "$SDV_PY_ROOT/.venv/Scripts/python.exe" data-raw/parity_loader_schemas.py``
(``SDV_PY_COMMIT`` overrides the commit recorded, for a ``git archive`` export that is not a checkout).
"""

import datetime
import json
import os
import pathlib
import subprocess
import sys

SDV_PY = os.environ["SDV_PY_ROOT"]
sys.path.insert(0, SDV_PY)
import polars as pl  # noqa: E402
import sportsdataverse.mlb as mlb  # noqa: E402

OUT = (
    pathlib.Path(__file__).resolve().parents[1]
    / "tests"
    / "testthat"
    / "fixtures"
    / "loader_parity"
)
OUT.mkdir(parents=True, exist_ok=True)

MLB_SEASON = 2020  # the short season: the smallest per-season MLB files
NCAA_SEASON = 2024

# (baseballr loader, sdv-py loader, season or None for a season-less file)
LOADERS = [
    # pre-computed model tables (tags mlb_{hitting,pitching,fielding}_models, mlb_game_state)
    ("load_mlb_expected_stats", "load_mlb_expected_stats", MLB_SEASON),
    ("load_mlb_expected_hr", "load_mlb_expected_hr", MLB_SEASON),
    ("load_mlb_batter_projection", "load_mlb_batter_projection", MLB_SEASON),
    ("load_mlb_stuff_plus", "load_mlb_stuff_plus", MLB_SEASON),
    ("load_mlb_command_plus", "load_mlb_command_plus", MLB_SEASON),
    ("load_mlb_xera", "load_mlb_xera", MLB_SEASON),
    ("load_mlb_oaa", "load_mlb_oaa", MLB_SEASON),
    ("load_mlb_catcher_framing", "load_mlb_catcher_framing", MLB_SEASON),
    ("load_mlb_oaa_direction", "load_mlb_oaa_direction", MLB_SEASON),
    ("load_mlb_re24_matrix", "load_mlb_re24_matrix", MLB_SEASON),
    ("load_mlb_we_table", "load_mlb_we_table", MLB_SEASON),
    ("load_mlb_wpa", "load_mlb_wpa", MLB_SEASON),
    ("load_mlb_leverage_index", "load_mlb_leverage_index", MLB_SEASON),
    # MLB play-by-play family (tags mlb_pbp, mlb_pitches, mlb_runners, mlb_schedules, mlb_statcast)
    ("load_mlb_pbp", "load_mlb_pbp", MLB_SEASON),
    ("load_mlb_pitches", "load_mlb_pitches", MLB_SEASON),
    ("load_mlb_runners", "load_mlb_runners", MLB_SEASON),
    ("load_mlb_schedule", "load_mlb_schedule", MLB_SEASON),
    ("load_mlb_statcast", "load_mlb_statcast", MLB_SEASON),
    # NCAA release tables
    ("load_ncaa_baseball_pbp", "load_ncaa_baseball_pbp", NCAA_SEASON),
    ("load_ncaa_baseball_schedule", "load_ncaa_baseball_schedule", NCAA_SEASON),
    ("load_ncaa_baseball_teams", "load_ncaa_baseball_teams", NCAA_SEASON),
    ("load_ncaa_baseball_games", "load_ncaa_baseball_games", NCAA_SEASON),
    ("load_ncaa_baseball_linescore", "load_ncaa_baseball_linescore", NCAA_SEASON),
    ("load_ncaa_baseball_player_stats", "load_ncaa_baseball_player_stats", NCAA_SEASON),
    ("load_ncaa_baseball_rosters", "load_ncaa_baseball_rosters", NCAA_SEASON),
    (
        "load_ncaa_baseball_situational_stats",
        "load_ncaa_baseball_situational_stats",
        NCAA_SEASON,
    ),
    ("load_ncaa_baseball_team_stats", "load_ncaa_baseball_team_stats", NCAA_SEASON),
    # sdv-reference-data tables (tags mlb_groups, ncaa_baseball_groups, mlb_parks)
    ("load_mlb_groups", "load_mlb_groups", None),
    ("load_mlb_group_seasons", "load_mlb_group_seasons", None),
    ("load_mlb_group_aliases", "load_mlb_group_aliases", None),
    ("load_mlb_team_group_seasons", "load_mlb_team_group_seasons", NCAA_SEASON),
    ("load_mlb_team_aliases", "load_mlb_team_aliases", None),
    ("load_ncaa_baseball_groups", "load_ncaa_baseball_groups", None),
    ("load_ncaa_baseball_group_seasons", "load_ncaa_baseball_group_seasons", None),
    ("load_ncaa_baseball_group_aliases", "load_ncaa_baseball_group_aliases", None),
    (
        "load_ncaa_baseball_team_group_seasons",
        "load_ncaa_baseball_team_group_seasons",
        NCAA_SEASON,
    ),
    ("load_mlb_park_dimensions", "load_mlb_park_dimensions", None),
]

# Columns the sdv-py loader adds from another release after the read. They are not in the release file, which is what
# this fixture pins, so they are left out of the entry.
ADDED_BY_LOADER = {"load_mlb_pbp": ["game_type"]}  # joined from the season's mlb_schedules


def _commit() -> str:
    if os.environ.get("SDV_PY_COMMIT"):
        return os.environ["SDV_PY_COMMIT"]
    return subprocess.run(
        ["git", "-C", SDV_PY, "rev-parse", "--short=11", "HEAD"],
        capture_output=True,
        text=True,
        check=True,
    ).stdout.strip()


def _fingerprint(s) -> dict:
    """Null count, plus the sum of a numeric/boolean column or the distinct count of a string column."""
    out = {"nulls": s.null_count()}
    if s.dtype.is_numeric():
        out["sum"] = float(s.cast(pl.Float64).sum())
    elif s.dtype == pl.Boolean:
        out["sum"] = int(s.cast(pl.Int64).sum())
    elif s.dtype == pl.String:
        out["n_unique"] = s.drop_nulls().n_unique()
    return out


def main() -> None:
    entries = []
    for r_name, py_name, season in LOADERS:
        fn = getattr(mlb, py_name)
        df = fn() if season is None else fn(seasons=season)
        df = df.drop(ADDED_BY_LOADER.get(py_name, []))
        if df.height == 0:
            raise RuntimeError(
                f"{py_name}({season}) returned no rows; pick another season"
            )
        entries.append(
            {
                "r": r_name,
                "py": py_name,
                "season": season,
                "n_rows": df.height,
                "columns": [[name, str(dtype)] for name, dtype in df.schema.items()],
                "values": {
                    name: _fingerprint(df.get_column(name)) for name in df.columns
                },
            }
        )
        print(f"{py_name}({season}): {df.height} rows x {df.width} columns")
    out = {
        "sdvpy_commit": _commit(),
        "recorded_at": datetime.date.today().isoformat(),
        "loaders": entries,
    }
    path = OUT / "sdvpy_loader_schemas.json"
    path.write_text(json.dumps(out, indent=1) + "\n", encoding="utf-8")
    print(f"wrote {path}")


if __name__ == "__main__":
    main()
