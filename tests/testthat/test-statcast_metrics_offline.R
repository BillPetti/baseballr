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
