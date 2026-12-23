# Build tests/testthat/fixtures/umpires/, used by the offline tests of
# load_umpire_ids(): five real games as the mlb_officials release has them, and
# the same games from the file load_umpire_ids() read until 2.1.0 (a Box CSV
# frozen at 2022-09-07), so the tests can hold the new output to the old one.
# Run from the package root (needs network):
#   Rscript data-raw/umpires_fixture.R

suppressMessages(devtools::load_all(".", quiet = TRUE))

games <- c(
  233760, # 2008-03-31, four umpires, same in both files
  317938, # postponed 2012-04-20, played 2012-04-21: the old file has both crews
  563411, # 2018 World Series, six umpires
  632191, # 2021-04-10 night game, which the old file dates 2021-04-11
  663463  # 2022-05-03, four umpires, same in both files
)
seasons <- c(2008, 2012, 2018, 2021, 2022)
out <- file.path("tests", "testthat", "fixtures", "umpires")
dir.create(out, showWarnings = FALSE, recursive = TRUE)

tmp <- tempfile(fileext = ".csv")
utils::download.file("https://app.box.com/shared/static/x20ahfe5e3a3y9sknz3g5y2ojbef3fzx.csv",
                     tmp, mode = "wb")
old <- data.table::fread(tmp, encoding = "UTF-8")
data.table::fwrite(old[old$game_pk %in% games, ], file.path(out, "box_umpires.csv"))

officials <- do.call(rbind, lapply(seasons, function(season) {
  x <- as.data.frame(rds_from_url(paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_officials/mlb_officials_", season, ".rds"
  )))
  x[x$game_pk %in% games, ]
}))
rownames(officials) <- NULL
saveRDS(officials, file.path(out, "mlb_officials.rds"), compress = "xz", version = 2)
message(nrow(officials), " release rows, ", sum(old$game_pk %in% games), " old rows")
