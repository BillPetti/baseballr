### Parity oracle for sportsdataverse-py's baseball game story:
###   sportsdataverse/mlb/mlb_game_story.py (adapter) +
###   sportsdataverse/mlb/mlb_run_expectancy.py (pbp_base_out_states) +
###   sportsdataverse/_common/game_story.py (core) -> mlb_game_story()
###
### Inputs are real released MLB games (and the same games edited one way per
### case); the oracle is sportsdataverse-py's output, keyed by `case`
### (fixtures/game_story/README.md and data-raw/parity_game_story_oracle.py).

skip_on_cran()

gs_fixture <- function() readRDS(testthat::test_path("fixtures", "game_story", "game_story.rds"))

gs_frames <- c("summary", "edges", "moment", "periods", "runs", "performers")

gs_case <- function(x, case) {
  x <- x[x$case == case, , drop = FALSE]
  x[, names(x) != "case", drop = FALSE]
}

gs_story <- function(fx, case, ...) {
  i <- fx$inputs
  mlb_game_story(gs_case(i$pbp, case), gs_case(i$schedule, case), gs_case(i$wpa, case), i$re24, ...)
}

gs_expect_frame <- function(r, o, info) {
  expect_identical(names(r), names(o), info = info)
  expect_equal(nrow(r), nrow(o), info = info)
  if (nrow(r) != nrow(o)) return(invisible())
  for (col in names(o)) {
    i <- paste(info, col)
    if (is.double(r[[col]])) {
      # float sums: the two engines add in different orders
      expect_equal(r[[col]], as.double(o[[col]]), tolerance = 1e-9, info = i)
    } else {
      expect_identical(as.character(r[[col]]), as.character(o[[col]]), info = i)
    }
  }
}

test_that("mlb_game_story matches sportsdataverse-py on every frame, row and column", {
  fx <- gs_fixture()
  cases <- unique(fx$inputs$pbp$case)
  expect_setequal(cases, c("as_released", "null_game_key", "no_wpa", "tie", "pbp_twice"))
  for (case in cases) {
    story <- NULL
    if (case == "null_game_key") {
      expect_warning(
        story <- gs_story(fx, case),
        "dropped rows without a.*3 pbp, 1 schedule, 1 wpa"
      )
    } else {
      expect_no_warning(story <- gs_story(fx, case))
    }
    expect_identical(names(story), gs_frames)
    for (f in gs_frames) {
      gs_expect_frame(story[[f]], gs_case(fx$oracle[[f]], case), paste(case, f))
    }
  }
})

test_that("the frames have their documented columns and types", {
  fx <- gs_fixture()
  story <- gs_story(fx, "as_released")
  for (f in gs_frames) {
    expect_s3_class(story[[f]], "tbl_df")
    expect_identical(names(story[[f]]), names(baseballr:::.GS_SCHEMAS[[f]]), info = f)
    expect_identical(unname(vapply(story[[f]], typeof, "")), unname(baseballr:::.GS_SCHEMAS[[f]]), info = f)
  }
  # extra innings keep their number and are overtime
  per <- story$periods[story$periods$game_id == 716356L, ]
  expect_identical(per$period_label, as.character(1:11))
  expect_identical(per$is_overtime, 1:11 > 9)
  # the staffs' runs saved come to within a run or so of the margin
  s <- story$summary
  acct <- story$edges[story$edges$kind == "accounting", ]
  gap <- vapply(s$game_id, function(g) sum(acct$points_worth[acct$game_id == g]), 0) - s$margin
  expect_lt(max(abs(gap)), 1.5)
})

test_that("the release's wpa is moved back to the plate appearance that made it", {
  fx <- gs_fixture()
  story <- gs_story(fx, "as_released")
  w <- gs_case(fx$inputs$wpa, "as_released")
  # the wpa release has no postseason games: the World Series game falls back to its deciding score
  expect_identical(story$moment$rule[story$moment$game_id == 748542L], "deciding_score")
  scored <- story$moment[story$moment$rule == "max_abs_wpa", ]
  expect_identical(nrow(scored), 4L)
  for (k in seq_len(nrow(scored))) {
    m <- scored[k, ]
    nxt <- w$wpa[as.integer(w$game_id) == m$game_id & w$at_bat_index == m$order + 1L]
    expect_equal(nxt, m$wpa)
  }
})

test_that("wpa already on its own plate appearance is read as it is", {
  fx <- gs_fixture()
  i <- fx$inputs
  pbp <- gs_case(i$pbp, "as_released")
  sched <- gs_case(i$schedule, "as_released")
  w <- gs_case(i$wpa, "as_released")
  # the same values, each on the plate appearance that made it and no closing row
  own <- w
  own$at_bat_index <- own$at_bat_index - 1L
  own <- own[own$at_bat_index >= 0 & !is.na(own$wpa), ]
  story <- mlb_game_story(pbp, sched, own, i$re24)
  expect_identical(story, mlb_game_story(pbp, sched, w, i$re24))
  expect_true("max_abs_wpa" %in% story$moment$rule)
  # both layouts in one call: each game is read by its own closing row
  first <- w$game_id == w$game_id[1]
  mixed <- rbind(w[first, ], own[own$game_id != w$game_id[1], ])
  expect_identical(mlb_game_story(pbp, sched, mixed, i$re24), story)
  # a pbp row without an index does not hide a game's closing row
  blank <- pbp[!duplicated(pbp$game_pk), ]
  blank$at_bat_index <- NA_integer_
  expect_identical(
    mlb_game_story(rbind(pbp, blank), sched, w, i$re24)$moment[, c("game_id", "order", "wpa")],
    story$moment[, c("game_id", "order", "wpa")]
  )
})

test_that("an extra half's automatic runner starts on second only past the 9th", {
  fx <- gs_fixture()
  i <- fx$inputs
  st <- function(gid) {
    pbp <- gs_case(i$pbp, "as_released")
    sched <- gs_case(i$schedule, "as_released")
    pbp <- pbp[pbp$game_pk == gid, ]
    games <- baseballr:::.mlb_gs_games(sched[sched$game_pk == gid, ], pbp)
    x <- baseballr:::.mlb_gs_states(pbp, i$re24, games)
    first <- !duplicated(paste(x$inning, x$half))
    x[first, ]
  }
  opens <- st(716356L)
  # every extra half opens with him on 2nd; two show him only through the run he scores
  expect_identical(opens$base_state[opens$inning > 9], rep("_2_", 4))
  expect_identical(sum(opens$runs_on_play[opens$inning > 9] > 0), 2L)
  expect_identical(unique(opens$base_state[opens$inning <= 9]), "___")
  # a World Series game has no automatic runner: its extra halves open empty
  ws <- st(748542L)
  expect_identical(ws$base_state[ws$inning > 9], rep("___", 4))
})

test_that("a matrix without a game's season or one of its states aborts", {
  fx <- gs_fixture()
  i <- fx$inputs
  pbp <- gs_case(i$pbp, "as_released")
  sched <- gs_case(i$schedule, "as_released")
  w <- gs_case(i$wpa, "as_released")
  expect_error(
    mlb_game_story(pbp, sched, w, i$re24[i$re24$season != 2023, ]),
    "no run expectancy for season 2023:",
    class = "rlang_error"
  )
  err <- expect_error(
    mlb_game_story(pbp, sched, w, i$re24[0, ]),
    "no run expectancy for seasons 2023 and 2024:"
  )
  expect_match(conditionMessage(err), "for them")
  expect_identical(rlang::call_name(err$call), "mlb_game_story")
  gap <- i$re24[!(i$re24$base_state == "1__" & i$re24$outs == 0), ]
  expect_error(mlb_game_story(pbp, sched, w, gap), "base-out states")
})

test_that("missing columns abort and empty inputs give empty frames", {
  fx <- gs_fixture()
  i <- fx$inputs
  pbp <- gs_case(i$pbp, "as_released")
  sched <- gs_case(i$schedule, "as_released")
  w <- gs_case(i$wpa, "as_released")
  expect_error(mlb_game_story(pbp[, names(pbp) != "outs"], sched, w, i$re24), "missing")
  expect_error(mlb_game_story(pbp, sched, w, i$re24[, names(i$re24) != "re"]), "missing")
  story <- mlb_game_story(pbp[0, ], sched[0, ], w[0, ], i$re24)
  expect_identical(names(story), gs_frames)
  expect_true(all(vapply(story, nrow, 0L) == 0L))
  for (f in gs_frames) {
    expect_identical(names(story[[f]]), names(baseballr:::.GS_SCHEMAS[[f]]), info = f)
  }
})
