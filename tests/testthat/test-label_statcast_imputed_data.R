
# Core Statcast columns plus the three columns label_statcast_imputed_data()
# adds (ila, ils, imputed). Asserted subset-direction so Savant schema changes
# do not break the test; the point is that the label columns are appended.
cols <- c(
  "pitch_type", "game_date", "release_speed", "player_name",
  "batter", "pitcher", "events", "description", "game_pk",
  "ila", "ils", "imputed"
)

test_that("Statcast - Label Imputed Data", {
  skip_statcast_test()
  skip_on_cran()

  statcast_df <- statcast_search("2017-05-01", "2017-05-02")
  if (is.null(statcast_df) || !is.data.frame(statcast_df) || nrow(statcast_df) == 0) {
    skip("No rows returned from Baseball Savant at test time")
  }
  x <- label_statcast_imputed_data(statcast_df)

  expect_in(sort(cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
})

test_that("the default launch values Savant serves today are labeled", {
  bip <- utils::read.csv(test_path("fixtures", "statcast_defaults", "balls_in_play.csv"), na.strings = "")
  x <- label_statcast_imputed_data(bip)

  expect_equal(nrow(x), nrow(bip))
  expect_equal(
    c(tapply(x$imputed, x$game_pk, sum)),
    c("414853" = 26, "414868" = 34, "490665" = 17, "565145" = 14, "634491" = 0)
  )
  # 82.9 mph at -21 degrees and 90.3 at -17: a grounder's defaults for an out and for a single
  grounders <- x[x$bb_type %in% "ground_ball" & x$launch_speed %in% c(82.9, 90.3) & x$launch_angle %in% c(-21, -17), ]
  expect_gt(nrow(grounders), 20)
  expect_true(all(grounders$imputed == 1))
})

test_that("balls in play from 2020 on are never labeled, unless the date is missing", {
  bip <- utils::read.csv(test_path("fixtures", "statcast_defaults", "balls_in_play.csv"), na.strings = "")
  late <- bip[bip$game_pk == 634491, ]
  late$game_date <- as.Date(late$game_date)
  expect_equal(sum(label_statcast_imputed_data(late)$imputed), 0)
  expect_equal(sum(label_statcast_imputed_data(late[names(late) != "game_date"])$imputed), 1)
})
