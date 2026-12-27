# Build tests/testthat/fixtures/statcast_final_pitches.rds: every pitch of three
# games of 2026-05-29, for the final-pitch flags of run_expectancy_code(). The
# first two ended in the top of the 9th, so the next game's first pitch is in the
# same half as their last one; no game's last at-bat was its longest.
# Run from the package root (needs network):
#   Rscript data-raw/statcast_final_pitches_fixture.R

suppressMessages(devtools::load_all(".", quiet = TRUE))

season <- load_mlb_statcast(2026)
games <- season[season$game_pk %in% c(822894, 822978, 823377), c(
  "game_pk", "inning", "inning_topbot", "at_bat_number", "pitch_number", "balls",
  "strikes", "outs_when_up", "on_1b", "on_2b", "on_3b", "bat_score", "events", "des"
)]
games <- as.data.frame(games)
rownames(games) <- NULL
saveRDS(games, file.path("tests", "testthat", "fixtures", "statcast_final_pitches.rds"),
        compress = "xz", version = 2)
message(nrow(games), " pitches, ", ncol(games), " columns")
