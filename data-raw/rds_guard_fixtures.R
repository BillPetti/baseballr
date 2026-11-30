# Builds tests/testthat/fixtures/rds_guard/ (see the README there).
#
# 1. altrep_strings.rds: the first 3 rows of the real
#    ncaa_baseball_games_2024.parquet release asset, written the way
#    baseballr-data writes its NCAA .rds (#457):
#    saveRDS(as.data.frame(arrow::read_parquet(...))), so its strings are
#    serialized arrow ALTREP vectors. Needs arrow.
# 2. altrep_read_without_arrow.rds: what readRDS() returns for (1) in an R
#    session without arrow (character columns zero-length), saved as is.
#    Run step 2 with arrow hidden, e.g. .libPaths() set to a library without it:
#      Rscript --vanilla data-raw/rds_guard_fixtures.R read
#
# Run: Rscript data-raw/rds_guard_fixtures.R write   (with arrow)
#      then the `read` step above (without arrow).
out <- file.path("tests", "testthat", "fixtures", "rds_guard")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
step <- commandArgs(trailingOnly = TRUE)[1]

if (identical(step, "write")) {
  src <- tempfile(fileext = ".parquet")
  utils::download.file(paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "ncaa_baseball_games/ncaa_baseball_games_2024.parquet"
  ), src, mode = "wb", quiet = TRUE)
  head3 <- tempfile(fileext = ".parquet")
  arrow::write_parquet(utils::head(arrow::read_parquet(src), 3), head3)
  saveRDS(as.data.frame(arrow::read_parquet(head3)), file.path(out, "altrep_strings.rds"))
} else if (identical(step, "read")) {
  stopifnot(!requireNamespace("arrow", quietly = TRUE))
  x <- suppressWarnings(readRDS(file.path(out, "altrep_strings.rds")))
  saveRDS(x, file.path(out, "altrep_read_without_arrow.rds"))
} else {
  stop("pass `write` (with arrow) or `read` (without arrow)")
}
