# Offline tests for the Statcast-based helpers. fixtures/statcast_one_game.rds holds
# every pitch of one 2024 game (built by data-raw/statcast_fixture.R), so these run
# without Baseball Savant.

statcast_game <- function() {
  readRDS(test_path("fixtures", "statcast_one_game.rds"))
}

test_that("run_expectancy_code() adds run-expectancy columns", {
  skip_on_cran()
  df <- statcast_game()
  pa <- run_expectancy_code(df, level = "plate appearance")
  expect_s3_class(pa, "data.frame")
  expect_gt(nrow(pa), 0)
  expect_in(c("re24"), colnames(pa))
  pitch <- run_expectancy_code(df, level = "pitch")
  expect_s3_class(pitch, "data.frame")
  expect_gt(nrow(pitch), 0)
})

test_that("run_expectancy_code() scores an unseen next state NA, not 0", {
  skip_on_cran()
  # The table comes from innings 1-8 of the game itself, so a state first
  # reached in the 9th has no row: in this game, three plate appearances of
  # the top of the 9th end in one.
  pa <- run_expectancy_code(statcast_game(), level = "plate appearance")
  seen <- unique(pa$base_out_state[pa$inning < 9])
  over <- is.na(pa$next_base_out_state)
  unseen <- !over & !pa$next_base_out_state %in% seen
  expect_equal(sum(unseen), 3)
  expect_true(all(pa$inning[unseen] == 9))
  expect_true(all(is.na(pa$next_avg_re[unseen])))
  expect_true(all(is.na(pa$change_re[unseen])))
  expect_true(all(is.na(pa$re24[unseen])))
  # the end of a half-inning is still 0, and every other next state is scored
  expect_true(any(over))
  expect_true(all(pa$next_avg_re[over] == 0))
  expect_false(anyNA(pa$next_avg_re[!over & !unseen]))
  ok <- !unseen & !is.na(pa$avg_re)
  expect_equal(pa$re24[ok], pa$next_avg_re[ok] - pa$avg_re[ok] + pa$runs_scored_on_pitch[ok])

  pitch <- run_expectancy_code(statcast_game(), level = "pitch")
  seen <- unique(pitch$count_base_out_state[pitch$inning < 9])
  over <- is.na(pitch$next_count_base_out_state)
  unseen <- !over & !pitch$next_count_base_out_state %in% seen
  expect_gt(sum(unseen), 0)
  expect_true(all(is.na(pitch$next_avg_re[unseen])))
  expect_true(all(is.na(pitch$re24[unseen])))
  expect_true(all(pitch$next_avg_re[over] == 0))
  expect_false(anyNA(pitch$next_avg_re[!over & !unseen]))

  # the linear weights skip the NA events instead of returning NA
  lw <- linear_weights_savant(pa, level = "plate appearance")
  expect_false(anyNA(lw$linear_weights_above_average))
})

test_that("run_expectancy_code() marks the last pitch of each game and half-inning", {
  skip_on_cran()
  # Built by data-raw/statcast_final_pitches_fixture.R from the published pitches.
  df <- readRDS(test_path("fixtures", "statcast_final_pitches.rds"))
  o <- df[order(df$game_pk, df$at_bat_number, df$pitch_number), ]
  half <- paste(o$game_pk, o$inning, o$inning_topbot)
  # the cases that went wrong: games that end in the top of the 9th, each
  # followed by the top of another game's 1st, and none on its longest at-bat
  last <- o[!duplicated(o$game_pk, fromLast = TRUE), ]
  expect_identical(last$inning_topbot, c("Top", "Top", "Bot"))
  expect_true(all(last$pitch_number < tapply(o$pitch_number, o$game_pk, max)))

  pitch <- run_expectancy_code(df, level = "pitch")
  pitch <- pitch[order(pitch$game_pk, pitch$at_bat_number, pitch$pitch_number), ]
  expect_identical(pitch$final_pitch_game, as.numeric(!duplicated(o$game_pk, fromLast = TRUE)))
  expect_identical(pitch$final_pitch_inning, as.numeric(!duplicated(half, fromLast = TRUE)))

  pa <- run_expectancy_code(df, level = "plate appearance")
  expect_equal(sum(pa$final_pitch_game), 3)
  expect_equal(sum(pa$final_pitch_inning), length(unique(half)))
})

test_that("run_expectancy_code() counts runs that score on a half-inning's last play", {
  skip_on_cran()
  # Built by data-raw/statcast_last_play_runs_fixture.R from the published pitches.
  df <- readRDS(test_path("fixtures", "statcast_last_play_runs.rds"))
  key <- function(d) paste(d$inning, d$inning_topbot)
  scored <- tapply(df$post_bat_score, key(df), max) - tapply(df$bat_score, key(df), min)
  before_last <- tapply(df$bat_score, key(df), max) - tapply(df$bat_score, key(df), min)
  expect_setequal(names(which(scored > before_last)), c("6 Top", "6 Bot", "10 Bot"))

  # without post_bat_score, the play descriptions give the same runs
  for (input in list(df, df[setdiff(names(df), "post_bat_score")])) {
    for (level in c("pitch", "plate appearance")) {
      out <- run_expectancy_code(input, level = level)
      runs <- tapply(out$bat_score_end_inning - out$bat_score_start_inning, key(out), max)
      expect_equal(runs[names(scored)], scored)
      expect_equal(out$runs_to_end_inning, out$bat_score_end_inning - out$bat_score)
    }
  }
})

test_that("run_expectancy_table() returns a base-out state table", {
  skip_on_cran()
  df <- run_expectancy_code(statcast_game(), level = "plate appearance")
  re <- run_expectancy_table(df)
  expect_s3_class(re, "data.frame")
  expect_gt(nrow(re), 0)
})

test_that("linear_weights_savant() returns weights per event", {
  skip_on_cran()
  df <- run_expectancy_code(statcast_game(), level = "plate appearance")
  lw <- linear_weights_savant(df, level = "plate appearance")
  expect_s3_class(lw, "data.frame")
  expect_gt(nrow(lw), 0)
})

test_that("statline_from_statcast() summarises the game", {
  skip_on_cran()
  local_http_fixtures()   # it fetches FanGraphs wOBA weights via fg_guts()
  st <- statline_from_statcast(statcast_game(), base = "pa")
  expect_s3_class(st, "data.frame")
  expect_equal(nrow(st), 1)
})

test_that("edge_code() labels pitch locations", {
  skip_on_cran()
  df <- statcast_game()
  df$b_height <- "6-2"   # Statcast has no batter height; edge_code() wants feet-inches
  ec <- edge_code(df, height_var_name = "b_height")   # plate_x / plate_z / description mapped in
  expect_s3_class(ec, "data.frame")
  expect_equal(nrow(ec), nrow(df))
  expect_in(c("location", "Heart", "OutOfZone"), colnames(ec))
  expect_true(any(!is.na(ec$location)))
  expect_equal(sum(ec$called_strike), sum(df$description == "called_strike"))
  expect_equal(sum(ec$swing > 0), sum(df$description %in% c(
    "swinging_strike", "swinging_strike_blocked", "foul", "foul_tip", "foul_bunt", "hit_into_play"
  )))
})

test_that("edge_code() reads the heights mlb_people() returns", {
  skip_on_cran()
  df <- statcast_game()
  # each batter's height as MLB's feed for this game (744875) gives it
  heights <- c(
    `457705` = "5' 10\"", `545121` = "5' 11\"", `572191` = "6' 4\"",
    `592696` = "6' 0\"", `608841` = "6' 4\"", `642133` = "6' 3\"", `645302` = "6' 0\"",
    `656180` = "6' 4\"", `656582` = "5' 11\"", `657041` = "5' 11\"",
    `658668` = "6' 1\"", `660688` = "5' 11\"", `663647` = "5' 11\"",
    `665833` = "6' 7\"", `668804` = "6' 2\"", `669261` = "6' 1\"", `675961` = "6' 1\"",
    `680779` = "5' 11\"", `682928` = "6' 0\"", `702358` = "6' 2\""
  )
  df$b_height <- unname(heights[as.character(df$batter)])
  dashed <- df
  dashed$b_height <- sub("' ", "-", sub('"', "", df$b_height, fixed = TRUE), fixed = TRUE)
  ec <- expect_no_warning(edge_code(df))
  expect_false(anyNA(ec$b_height_inch))
  expect_identical(range(ec$b_height_inch), c(70, 79))
  expect_false(anyNA(ec$location[!is.na(ec$px) & !is.na(ec$pz)]))
  same <- setdiff(colnames(ec), "b_height")
  expect_identical(ec[same], edge_code(dashed)[same])
  df$b_height <- factor(df$b_height)
  expect_identical(edge_code(df)[same], ec[same])
})

test_that("edge_code() warns about a height it can't read", {
  skip_on_cran()
  df <- statcast_game()
  df$b_height <- "74"
  expect_warning(ec <- edge_code(df), "74")
  expect_true(all(is.na(ec$b_height_inch)))
})

test_that("ggspraychart() builds a ggplot from batted balls", {
  skip_on_cran()
  df <- statcast_game()
  df <- df[!is.na(df$hc_x) & !is.na(df$hc_y), , drop = FALSE]
  plain <- ggspraychart(df)
  expect_s3_class(ggplot2::ggplot_build(plain), "ggplot_built")
  events <- sort(unique(df$events))
  pal <- stats::setNames(grDevices::hcl.colors(length(events)), events)
  filled <- ggspraychart(df, fill_value = "events", fill_palette = pal, fill_legend_title = "Event")
  expect_s3_class(ggplot2::ggplot_build(filled), "ggplot_built")
  dens <- ggspraychart(df, density = TRUE)
  expect_s3_class(dens, "ggplot")
  skip_if_not_installed("MASS")   # ggplot2 needs it to compute the 2D density
  expect_s3_class(ggplot2::ggplot_build(dens), "ggplot_built")
})
