base <- "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/"

spin_board <- function() readRDS(test_path("fixtures", "spin_direction", "board_2025.rds"))

test_that("load_mlb_savant_leaderboard() reads one file per season from the board's release", {
  skip_on_cran()
  seen <- character()
  local_mocked_bindings(rds_from_url = function(url) {
    seen <<- c(seen, url)
    data.table::as.data.table(spin_board())
  })
  x <- load_mlb_savant_leaderboard("spin_direction", seasons = 2024:2025)
  expect_identical(seen, paste0(
    base, "mlb_savant_spin_direction/mlb_savant_spin_direction_", 2024:2025, ".rds"
  ))
  expect_s3_class(x, "baseballr_data")
  expect_match(attr(x, "baseballr_type"), "spin_direction")
  expect_equal(nrow(x), 2 * nrow(spin_board()))
  expect_in(c("season", "variant", "last_name, first_name"), names(x))
})

test_that("load_mlb_savant_leaderboard() starts each board at its own first season", {
  skip_on_cran()
  seen <- character()
  local_mocked_bindings(
    rds_from_url = function(url) {
      seen <<- c(seen, url)
      data.table::data.table(season = 1L)
    },
    most_recent_mlb_season = function() 2026
  )
  load_mlb_savant_leaderboard("bat_tracking", seasons = TRUE)
  expect_identical(sub(".*_(\\d{4})[.]rds$", "\\1", seen), as.character(2023:2026))
  expect_error(load_mlb_savant_leaderboard("bat_tracking", seasons = 2022), "min_season")
  expect_error(load_mlb_savant_leaderboard("bat_speed"), "must be one of")
  expect_error(load_mlb_savant_leaderboard(), "board")
  expect_error(load_mlb_savant_leaderboard("bat_tracking", 2024, year = 2024), "must be empty")
  expect_length(seen, 4L)
})

test_that("every Savant board is documented with its first season", {
  skip_on_cran()
  path <- test_path("..", "..", "man", "load_mlb_savant_leaderboard.Rd")
  skip_if_not(file.exists(path), "man/ is not in an installed package")
  text <- paste(readLines(path), collapse = "\n")
  expect_length(.mlb_savant_boards, 36L)
  for (b in names(.mlb_savant_boards)) {
    expect_match(text, paste0("\\code{", b, "} \\tab ", .mlb_savant_boards[[b]]), fixed = TRUE)
  }
})

test_that("statcast_spin_direction_comparison() equals sportsdataverse-py on real rows", {
  skip_on_cran()
  expected <- read.csv(test_path("fixtures", "spin_direction", "expected_ff_cu_2025.csv"))
  for (view in c(TRUE, FALSE)) {
    x <- as.data.frame(statcast_spin_direction_comparison(
      2025, "FF", "CU", board = spin_board(), pitcher_view = view
    ))
    want <- expected[(expected$pitcher_view == "true") == view, -1]
    expect_equal(nrow(x), 9L)
    expect_equal(x, want, ignore_attr = TRUE, tolerance = 1e-9)
  }
})

test_that("statcast_spin_direction_comparison() takes names, swaps and filters", {
  skip_on_cran()
  board <- spin_board()
  ab <- statcast_spin_direction_comparison(2025, "4-seam fastball", " cu ", board = board)
  ba <- statcast_spin_direction_comparison(2025, "CU", "FF", board = board)
  expect_setequal(ab$player_id, ba$player_id)
  i <- match(ab$player_id, ba$player_id)
  expect_equal(ab$measured_diff, -ba$measured_diff[i])
  expect_false(is.unsorted(abs(ab$measured_diff)))

  # a pitch thrown exactly min_pitches times stays
  low <- pmin(ab$n_pitches_a, ab$n_pitches_b)
  some <- statcast_spin_direction_comparison(2025, "FF", "CU", board = board, min_pitches = max(low))
  expect_identical(some$player_id, ab$player_id[low == max(low)])

  # only the season asked for, by the season column or the website's year column
  other <- board
  other$season <- 2024L
  both <- rbind(board, other)
  expect_equal(nrow(statcast_spin_direction_comparison(2025, "FF", "CU", board = both)), 9L)
  other$season <- NULL
  other$year <- 2024L
  expect_equal(nrow(statcast_spin_direction_comparison(2025, "FF", "CU", board = other)), 0L)
  expect_equal(nrow(statcast_spin_direction_comparison(2024, "FF", "CU", board = other)), 9L)
})

test_that("statcast_spin_direction_comparison() refuses a bad request before reading anything", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = function(url) stop("no download expected"))
  expect_error(statcast_spin_direction_comparison(2025, "FF", "ff"), "two different pitches")
  expect_error(statcast_spin_direction_comparison(2025, "FF", "KN"), "pitch_b")
  expect_error(statcast_spin_direction_comparison(2019), "2020 or later")
  expect_error(statcast_spin_direction_comparison(2024:2025), "one year")
  expect_error(statcast_spin_direction_comparison(2019, board = spin_board()), "2020 or later")
  expect_error(statcast_spin_direction_comparison(), "season")
})

test_that("statcast_spin_direction_comparison() keeps its columns when the board is empty", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = function(url) data.table::data.table())
  x <- statcast_spin_direction_comparison(2025)
  full <- statcast_spin_direction_comparison(2025, "FF", "CU", board = spin_board())
  expect_equal(nrow(x), 0L)
  expect_identical(lapply(as.data.frame(x), typeof), lapply(as.data.frame(full), typeof))
})

test_that("load_mlb_savant_leaderboard() live: every board has its first and 2025 seasons", {
  skip_load_test()
  skip_on_cran()
  for (b in names(.mlb_savant_boards)) {
    x <- load_mlb_savant_leaderboard(b, seasons = c(.mlb_savant_boards[[b]], 2025))
    expect_in(c("season", "variant"), names(x))
    expect_setequal(unique(x$season), c(.mlb_savant_boards[[b]], 2025L))
  }
})
