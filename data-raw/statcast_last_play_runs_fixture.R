# Build tests/testthat/fixtures/statcast_last_play_runs.rds: every pitch of one
# 2026 game (824478, 2026-08-17) in which runs scored on the last play of three
# half-innings, both halves of the 6th and the bottom of the 10th, for the
# half-inning runs of run_expectancy_code().
# Run from the package root (needs network):
#   Rscript data-raw/statcast_last_play_runs_fixture.R

suppressMessages(devtools::load_all(".", quiet = TRUE))

season <- load_mlb_statcast(2026)
game <- season[season$game_pk == 824478, c(
  "game_pk", "inning", "inning_topbot", "at_bat_number", "pitch_number", "balls",
  "strikes", "outs_when_up", "on_1b", "on_2b", "on_3b", "bat_score",
  "post_bat_score", "events", "des"
)]
game <- as.data.frame(game)
rownames(game) <- NULL
saveRDS(game, file.path("tests", "testthat", "fixtures", "statcast_last_play_runs.rds"),
        compress = "xz", version = 2)
message(nrow(game), " pitches, ", ncol(game), " columns")
