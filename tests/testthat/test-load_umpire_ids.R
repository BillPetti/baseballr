cols <- c(
  "id", "position", "name", "game_pk", "game_date"
)

# Offline: real rows of both sources, see fixtures/umpires/README.md
officials <- readRDS(test_path("fixtures", "umpires", "mlb_officials.rds"))
box <- data.table::fread(test_path("fixtures", "umpires", "box_umpires.csv"),
                         encoding = "UTF-8")

read_fixture <- function(url) {
  season <- as.integer(sub(".*_(\\d{4})\\.rds$", "\\1", url))
  data.table::as.data.table(officials[officials$season == season, ])
}

by_game <- function(x) {
  x <- as.data.frame(x)[cols]
  x <- x[order(x$game_pk, x$position), ]
  rownames(x) <- NULL
  x
}

test_that("load_umpire_ids() returns the columns, types and rows of the old file", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = read_fixture)
  x <- load_umpire_ids()

  expect_s3_class(x, "baseballr_data")
  expect_identical(names(x), c(cols, "season", "game_type"))
  expect_identical(lapply(x[cols], class), lapply(as.data.frame(box)[cols], class))

  # same crew on the same date in both sources
  same <- c(233760L, 563411L, 663463L)
  expect_equal(by_game(x[x$game_pk %in% same, ]), by_game(box[box$game_pk %in% same, ]))
  expect_setequal(x$position[x$game_pk == 563411L], c("HP", "1B", "2B", "3B", "LF", "RF"))

  # the old file dated this night game a day late; nothing else differs
  shifted <- by_game(box[box$game_pk == 632191L, ])
  shifted$game_date <- shifted$game_date - 1L
  expect_equal(by_game(x[x$game_pk == 632191L, ]), shifted)

  # postponed: one crew, the one of the day it was played
  expect_equal(by_game(x[x$game_pk == 317938L, ]),
               by_game(box[box$game_pk == 317938L & box$game_date == "2012-04-21", ]))
})

test_that("load_umpire_ids() is newest first, home plate first within a game", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = read_fixture)
  x <- load_umpire_ids(c(2008, 2018, 2022))
  expect_identical(unique(x$game_pk), c(663463L, 563411L, 233760L))
  expect_identical(x$position[x$game_pk == 663463L], c("HP", "1B", "2B", "3B"))
})

test_that("load_umpire_ids() defaults to every season since 2008", {
  skip_on_cran()
  seen <- character()
  local_mocked_bindings(rds_from_url = function(url) {
    seen <<- c(seen, url)
    data.table::data.table()
  })
  x <- load_umpire_ids()
  expect_equal(seen, paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_officials/mlb_officials_", 2008:most_recent_mlb_season(), ".rds"
  ))
  # nothing published: no rows, but the documented columns and types
  local_mocked_bindings(rds_from_url = read_fixture)
  full <- load_umpire_ids(2022)
  expect_identical(nrow(x), 0L)
  expect_identical(lapply(x, class), lapply(full, class))
})

test_that("load_umpire_ids() rejects a stray argument", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = read_fixture)
  expect_error(load_umpire_ids(2022, season = 2021), class = "rlib_error_dots_nonempty")
})

test_that("load_umpire_ids() writes the same rows to a database", {
  skip_on_cran()
  written <- NULL
  local_mocked_bindings(rds_from_url = read_fixture)
  local_mocked_bindings(dbWriteTable = function(conn, name, value, ...) {
    written <<- list(conn = conn, name = name, value = value)
  }, .package = "DBI")
  expect_null(load_umpire_ids(2022, dbConnection = "con", tablename = "umpires"))
  expect_identical(written[c("conn", "name")], list(conn = "con", name = "umpires"))
  expect_equal(as.data.frame(written$value), as.data.frame(load_umpire_ids(2022)),
               ignore_attr = TRUE)
})

test_that("load_umpire_ids() keeps a position it does not know", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = function(url) {
    x <- read_fixture(url)
    x$official_position[1] <- "Replay Official"
    x
  })
  expect_identical(load_umpire_ids(2022)$position, c("Replay Official", "1B", "2B", "3B"))
})

test_that("load_umpire_ids() names a column the release no longer has", {
  skip_on_cran()
  local_mocked_bindings(rds_from_url = function(url) {
    x <- read_fixture(url)
    names(x)[names(x) == "official_id"] <- "umpire_id"
    x
  })
  expect_error(load_umpire_ids(2022), "official_id")
})

test_that("get_umpire_ids_petti() is load_umpire_ids()", {
  skip_on_cran()
  expect_identical(get_umpire_ids_petti, load_umpire_ids)
})

test_that("Load Umpire IDs", {
  skip_load_test()
  skip_on_cran()

  # a finished season past the old file's end (2022-09-07)
  x <- load_umpire_ids(2023)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No rows returned from endpoint at test time")
  }

  expect_in(sort(cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
  expect_true(all(c("HP", "1B", "2B", "3B") %in% x$position))
  expect_true(all(format(x$game_date, "%Y") == "2023"))
})
