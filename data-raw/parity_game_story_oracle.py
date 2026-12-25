"""Re-capture baseballr's game-story parity oracle from sdv-py.

Inputs are real released MLB games, read with sdv-py's loaders (``load_mlb_pbp`` / ``load_mlb_schedule`` /
``load_mlb_wpa`` / ``load_mlb_re24_matrix``: the sportsdataverse-data releases baseballr reads), projected to the
columns ``mlb_game_story()`` reads:

* 2024: 744802 (extra innings), 744795 (road win), 744797 (home win);
* 2023: 716356 (11 innings; the automatic runner scores on the first PA of the 10th and of the 11th, so no base
  shows him after it) and 748542 (World Series, 11 innings: no automatic runner, its extra halves open empty).

Cases (the ``case`` column of every frame): ``as_released``; ``null_game_key`` (three pbp rows without a
``game_pk``, the 748542 schedule row without one, one wpa row without a ``game_id``: dropped with one warning);
``no_wpa`` (``wpa`` null: the deciding-score moment); ``tie`` (744795's finals both set to the home score) and
``pbp_twice`` (716356's pbp and schedule rows passed twice: each PA counts once).

The two error cases have no oracle; the script checks that sdv-py raises on them: ``re24`` without the 2023 matrix,
and without the ``1__`` / 0 outs state.

Writes ``tests/testthat/fixtures/game_story/game_story.rds``: ``list(inputs = list(pbp, schedule, wpa, re24),
oracle = list(summary, edges, moment, periods, runs, performers))``, every frame with ``case`` in front (``re24``
is shared by every case). Parquet is the hand-over; ``Rscript`` (with arrow) bundles it into the ``.rds`` so the
test needs neither arrow nor sdv-py.

Run: ``export SDV_PY_ROOT=<sdv-py checkout>; "$SDV_PY_ROOT/.venv/Scripts/python.exe" data-raw/parity_game_story_oracle.py``
(``GAME_STORY_DATA=<dir>`` reads ``mlb_{pbp,schedule,wpa,re24}_<season>.parquet`` from a local copy of the
releases instead of downloading them; ``GAME_STORY_STORED_INPUTS=1`` keeps the inputs already in the ``.rds`` and
refreshes only the oracle; ``GAME_STORY_RSCRIPT`` names the R binary, default ``Rscript``).
"""

import datetime
import os
import pathlib
import subprocess
import sys
import tempfile
import warnings

SDV_PY = os.environ["SDV_PY_ROOT"]
sys.path.insert(0, SDV_PY)
import polars as pl  # noqa: E402
from sportsdataverse.mlb import (  # noqa: E402
    load_mlb_pbp,
    load_mlb_re24_matrix,
    load_mlb_schedule,
    load_mlb_wpa,
)
from sportsdataverse.mlb.mlb_game_story import mlb_game_story  # noqa: E402

OUT = (
    pathlib.Path(__file__).resolve().parents[1]
    / "tests"
    / "testthat"
    / "fixtures"
    / "game_story"
)
OUT.mkdir(parents=True, exist_ok=True)
GAMES = {2024: [744802, 744795, 744797], 2023: [716356, 748542]}
COLS = {
    "pbp": [
        "game_pk",
        "at_bat_index",
        "inning",
        "half_inning",
        "outs",
        "home_score",
        "away_score",
        "post_on_first_id",
        "post_on_second_id",
        "post_on_third_id",
        "batter_id",
        "pitcher_id",
        "event",
        "description",
    ],
    "schedule": [
        "game_pk",
        "season",
        "home_team_id",
        "away_team_id",
        "home_score",
        "away_score",
    ],
    "wpa": ["game_id", "at_bat_index", "wpa"],
    "re24": ["season", "base_state", "outs", "re"],
}
LOADERS = {
    "pbp": load_mlb_pbp,
    "schedule": load_mlb_schedule,
    "wpa": load_mlb_wpa,
    "re24": load_mlb_re24_matrix,
}


def _read(name: str, season: int) -> pl.DataFrame:
    data = os.environ.get("GAME_STORY_DATA")
    if data:
        return pl.read_parquet(pathlib.Path(data) / f"mlb_{name}_{season}.parquet")
    return LOADERS[name]([season])


def _games(name: str) -> pl.DataFrame:
    parts = []
    for season, ids in GAMES.items():
        x = _read(name, season)
        if name != "re24":
            key = "game_id" if name == "wpa" else "game_pk"
            x = x.filter(pl.col(key).cast(pl.Int64).is_in(ids))
        parts.append(x.select(COLS[name]))
    return pl.concat(parts, how="vertical_relaxed")


def _rscript(code: str, tmp: str) -> None:
    f = (
        pathlib.Path(tmp) / "run.R"
    )  # a script file: a multi-line -e crashes Rscript on Windows
    f.write_text(code, encoding="utf-8")
    subprocess.run(
        [os.environ.get("GAME_STORY_RSCRIPT", "Rscript"), str(f)], check=True
    )


def _stored_inputs() -> dict[str, pl.DataFrame]:
    """The fixture's own inputs, every case included."""
    with tempfile.TemporaryDirectory() as tmp:
        t = pathlib.Path(tmp).as_posix()
        _rscript(
            f"""
            x <- readRDS("{(OUT / "game_story.rds").as_posix()}")$inputs
            for (k in names(x)) arrow::write_parquet(x[[k]], file.path("{t}", paste0(k, ".parquet")))
            """,
            tmp,
        )
        return {k: pl.read_parquet(f"{t}/{k}.parquet", memory_map=False) for k in COLS}


def _null_first(df: pl.DataFrame, key: str, n: int) -> pl.DataFrame:
    return df.with_columns(
        pl.when(pl.int_range(pl.len()) < n).then(None).otherwise(pl.col(key)).alias(key)
    )


def _new_cases(
    pbp: pl.DataFrame, sched: pl.DataFrame, wpa: pl.DataFrame
) -> dict[str, tuple]:
    twice = pl.col("game_pk") == 716356
    return {
        "as_released": (pbp, sched, wpa),
        "null_game_key": (
            _null_first(pbp, "game_pk", 3),
            sched.with_columns(
                pl.when(pl.col("game_pk") == 748542)
                .then(None)
                .otherwise(pl.col("game_pk"))
                .alias("game_pk")
            ),
            _null_first(wpa, "game_id", 1),
        ),
        "no_wpa": (
            pbp,
            sched,
            wpa.with_columns(pl.lit(None, dtype=pl.Float64).alias("wpa")),
        ),
        "tie": (
            pbp,
            sched.with_columns(
                pl.when(pl.col("game_pk") == 744795)
                .then(pl.col("home_score"))
                .otherwise(pl.col("away_score"))
                .alias("away_score")
            ),
            wpa,
        ),
        "pbp_twice": (
            pl.concat([pbp, pbp.filter(twice)]),
            pl.concat([sched, sched.filter(twice)]),
            wpa,
        ),
    }


if os.environ.get("GAME_STORY_STORED_INPUTS") == "1":
    stored = _stored_inputs()
    re24 = stored.pop("re24")
    cases = {
        c: tuple(x.filter(pl.col("case") == c).drop("case") for x in stored.values())
        for c in stored["pbp"]["case"].unique(maintain_order=True)
    }
else:
    re24 = _games("re24")
    cases = _new_cases(_games("pbp"), _games("schedule"), _games("wpa"))
pbp, sched, wpa = cases["as_released"]

frames: dict[str, list[pl.DataFrame]] = {}
inputs: dict[str, list[pl.DataFrame]] = {"pbp": [], "schedule": [], "wpa": []}
for case, (p, s, w) in cases.items():
    for name, x in zip(inputs, (p, s, w), strict=True):
        inputs[name].append(x.with_columns(pl.lit(case).alias("case")))
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        story = mlb_game_story(p, s, w, re24)
    msgs = [str(c.message) for c in caught if issubclass(c.category, UserWarning)]
    assert msgs == (
        ["game_story: dropped rows without a game_id (3 pbp, 1 schedule, 1 wpa)"]
        if case == "null_game_key"
        else []
    ), msgs
    for k, v in story.items():
        frames.setdefault(k, []).append(v.with_columns(pl.lit(case).alias("case")))

# the error cases: sdv-py raises on both
for bad, pattern in (
    (re24.filter(pl.col("season") != 2023), "season(s) [2023]"),
    (
        re24.filter(((pl.col("base_state") == "1__") & (pl.col("outs") == 0)) == False),
        "some PAs' base-out states",
    ),
):
    try:
        mlb_game_story(pbp, sched, wpa, bad)
    except ValueError as e:
        assert pattern in str(e), e
    else:
        raise AssertionError(f"sdv-py did not raise ({pattern})")

with tempfile.TemporaryDirectory() as tmp:
    t = pathlib.Path(tmp)
    for name, parts in inputs.items():
        pl.concat(parts, how="vertical_relaxed").select(
            "case", pl.exclude("case")
        ).write_parquet(t / f"in_{name}.parquet")
    re24.write_parquet(t / "in_re24.parquet")
    for k, parts in frames.items():
        out = pl.concat(parts, how="vertical_relaxed").select(
            "case", pl.exclude("case")
        )
        out.write_parquet(t / f"oracle_{k}.parquet")
        print(k, out.height)
    r = f"""
    rd <- function(f) as.data.frame(arrow::read_parquet(file.path("{t.as_posix()}", paste0(f, ".parquet"))))
    ins <- c("pbp", "schedule", "wpa", "re24")
    frames <- c("summary", "edges", "moment", "periods", "runs", "performers")
    x <- list(
      inputs = stats::setNames(lapply(paste0("in_", ins), rd), ins),
      oracle = stats::setNames(lapply(paste0("oracle_", frames), rd), frames)
    )
    saveRDS(x, "{(OUT / "game_story.rds").as_posix()}", version = 2)
    """
    _rscript(r, tmp)
rev = subprocess.check_output(
    ["git", "-C", SDV_PY, "rev-parse", "--short", "HEAD"], text=True
).strip()
# the README records the capture: the sdv-py commit and the date
print("sdv-py", rev, "captured", datetime.date.today().isoformat())
