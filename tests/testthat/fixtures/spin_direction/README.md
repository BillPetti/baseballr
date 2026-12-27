# Spin direction fixtures

- `board_2025.rds`: the rows of 11 pitchers, copied verbatim from
  `mlb_savant_spin_direction_2025.rds` in the `mlb_savant_spin_direction`
  release of sportsdataverse-data, read on 2026-12-24. Nine of them (four
  left-handed) throw both a four-seam fastball and a curveball, one only the
  fastball and one only the curveball.
- `expected_ff_cu_2025.csv`: `mlb_spin_direction_comparison(2025, "FF", "CU",
  board=...)` of sportsdataverse-py at 7752031e on those rows, once with
  `pitcher_view=True` and once with `False`, to 12 decimals.
