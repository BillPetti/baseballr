# ALTREP release-rds fixtures (#457)

Written by `data-raw/rds_guard_fixtures.R` on 2026-11-30 from the real `ncaa_baseball_games_2024.parquet` asset of
the `ncaa_baseball_games` sportsdataverse-data release:

- `altrep_strings.rds`: its first 3 rows written the way baseballr-data wrote every NCAA `.rds` in its
  2026-11-26/27 rebuild, `saveRDS(as.data.frame(arrow::read_parquet(...)))`, so the columns are serialized arrow
  ALTREP vectors (arrow 25.0.1, R 4.6.1).
- `altrep_read_without_arrow.rds`: what `readRDS()` returned for `altrep_strings.rds` in R 4.6.1 with arrow hidden
  from the library path, saved as is: a 3-row data frame whose columns are all zero-length.

The release files themselves were rebuilt as plain vectors in December 2026 (#461), so these files
keep the old form. `test-rds_altrep_guard.R` uses them to check that `rds_from_url()` drops such a file with one warning
instead of returning it.
