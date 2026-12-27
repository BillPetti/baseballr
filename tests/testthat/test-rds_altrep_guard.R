# rds_from_url() on a real release .rds that holds arrow ALTREP vectors (#457).
# test-release_retry.R covers the same check with hand-built frames. The files
# here come from the real ncaa_baseball_games_2024 release and are built by
# data-raw/rds_guard_fixtures.R (see fixtures/rds_guard/README.md).

guard_fixture <- function(name) test_path("fixtures", "rds_guard", name)

# Reads the fixture named by the URL's last part, as a download would.
# (url() does not decompress a file:// .rds, so the reader is swapped instead.)
read_guard_fixture <- function(url) readRDS(guard_fixture(basename(url)))

test_that("a real frame that lost its rows without arrow is dropped with one warning", {
  # What readRDS() returned for altrep_strings.rds in a session without arrow.
  broken <- readRDS(guard_fixture("altrep_read_without_arrow.rds"))
  expect_equal(.row_names_info(broken, type = 2L), 3L)
  expect_true(all(lengths(unclass(broken)) == 0L))
  expect_false(.rds_columns_complete(broken))

  local_mocked_bindings(
    .read_rds_url = read_guard_fixture,
    is_installed = function(pkg) FALSE
  )
  w <- expect_warning(
    x <- rds_from_url("https://x/altrep_read_without_arrow.rds"),
    "install.packages(\"arrow\")", fixed = TRUE, class = "baseballr_rds_incomplete"
  )
  expect_match(conditionMessage(w), "altrep_read_without_arrow.rds", fixed = TRUE)
  expect_s3_class(x, "data.table")
  expect_equal(dim(x), c(0L, 0L))
})

test_that("a loader drops the unreadable real file and keeps the other seasons", {
  good <- readRDS(test_path("fixtures", "statcast_one_game.rds"))
  local_mocked_bindings(.read_rds_url = function(url) {
    if (grepl("_2023", url, fixed = TRUE)) {
      readRDS(guard_fixture("altrep_read_without_arrow.rds"))
    } else {
      good
    }
  })
  expect_warning(
    x <- load_ncaa_baseball_pbp(2023:2024),
    "ncaa_baseball_pbp_2023.rds", fixed = TRUE, class = "baseballr_rds_incomplete"
  )
  expect_equal(nrow(x), nrow(good))
})

test_that("a real arrow .rds reads whole with arrow and is dropped without it", {
  skip_on_cran() # the warning text is R's own
  local_mocked_bindings(.read_rds_url = read_guard_fixture)
  url <- "https://x/altrep_strings.rds"
  if (requireNamespace("arrow", quietly = TRUE)) {
    expect_no_warning(x <- rds_from_url(url))
    expect_equal(nrow(x), 3L)
    expect_true(.rds_columns_complete(x))
    expect_false(anyNA(x$game_key))
  } else {
    # readRDS() warns once per column; only the one warning that names the file
    # is passed on, quoting them.
    ws <- list()
    x <- withCallingHandlers(rds_from_url(url), warning = function(w) {
      ws[[length(ws) + 1L]] <<- w
      invokeRestart("muffleWarning")
    })
    expect_length(ws, 1L)
    expect_s3_class(ws[[1]], "baseballr_rds_incomplete")
    expect_match(conditionMessage(ws[[1]]), "cannot unserialize ALTVEC", fixed = TRUE)
    expect_equal(dim(x), c(0L, 0L))
  }
})

test_that("the live parity byte search finds arrow vectors in a real file", {
  # test-load_parity_sdvpy.R looks for this text in every release .rds it reads.
  has_arrow <- function(file) {
    b <- memDecompress(readBin(file, "raw", file.size(file)), "unknown")
    length(grepRaw("arrow::array_", b, fixed = TRUE)) > 0
  }
  expect_true(has_arrow(guard_fixture("altrep_strings.rds")))
  expect_false(has_arrow(guard_fixture("altrep_read_without_arrow.rds")))
  expect_false(has_arrow(test_path("fixtures", "statcast_one_game.rds")))
})
