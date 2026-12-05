# A slow release download used to hit R's default 60 s timeout, and the
# loader returned the other seasons with only a vague warning.

# A reader that fails `fails` times, then returns `value`; records each call.
flaky <- function(fails, value = data.frame(x = 1)) {
  calls <- 0L
  timeouts <- numeric()
  f <- function(url) {
    calls <<- calls + 1L
    timeouts <<- c(timeouts, getOption("timeout"))
    if (calls <= fails) stop("Timeout of 60 seconds was reached")
    value
  }
  list(read = f, calls = function() calls, timeouts = function() timeouts)
}

test_that("a transient failure is retried with a raised timeout, then restored", {
  old <- options(timeout = 60)
  on.exit(options(old), add = TRUE)
  r <- flaky(2)
  expect_no_warning(out <- .read_release_asset("https://x/a_2024.rds", r$read))
  expect_equal(out, data.frame(x = 1))
  expect_equal(r$calls(), 3L)
  expect_equal(r$timeouts(), rep(150, 3))
  expect_equal(getOption("timeout"), 60)
})

test_that("a larger user timeout is kept", {
  old <- options(timeout = 3600)
  on.exit(options(old), add = TRUE)
  r <- flaky(0)
  .read_release_asset("https://x/a_2024.rds", r$read)
  expect_equal(r$timeouts(), 3600)
  expect_equal(getOption("timeout"), 3600)
})

test_that("a persistent failure warns with the url and returns a try-error", {
  old <- options(timeout = 60)
  on.exit(options(old), add = TRUE)
  r <- flaky(Inf)
  expect_warning(
    out <- .read_release_asset("https://x/a_2024.rds", r$read),
    "a_2024.rds.*incomplete"
  )
  expect_s3_class(out, "try-error")
  expect_equal(r$calls(), 3L)
  expect_equal(getOption("timeout"), 60)
})

test_that("a 404 is not retried", {
  calls <- 0L
  read <- function(url) {
    calls <<- calls + 1L
    warning("cannot open URL 'u': HTTP status was '404 Not Found'")
    stop("cannot open the connection")
  }
  expect_warning(.read_release_asset("https://x/a_1800.rds", read), "a_1800.rds")
  expect_equal(calls, 1L)
})

test_that("warnings from a read that succeeds are passed on", {
  read <- function(url) {
    warning("a note from the reader")
    1
  }
  expect_warning(out <- .read_release_asset("https://x/a_2024.rds", read), "a note from the reader")
  expect_equal(out, 1)
})

test_that("a loader keeps the seasons that load and names the one that failed", {
  old <- options(timeout = 60)
  on.exit(options(old), add = TRUE)
  calls <- 0L
  local_mocked_bindings(.read_rds_url = function(url) {
    calls <<- calls + 1L
    if (endsWith(url, "_2024.rds")) stop("Timeout of 60 seconds was reached")
    data.frame(season = 2023L, game_id = 1L)
  })
  expect_warning(
    out <- load_ncaa_baseball_pbp(2023:2024),
    "ncaa_baseball_pbp_2024.rds", fixed = TRUE
  )
  expect_equal(nrow(out), 1L)
  expect_equal(out$season, 2023L)
  expect_setequal(names(out), c("season", "game_id"))
  expect_equal(calls, 4L)
  expect_s3_class(out, "baseballr_data")
  expect_s3_class(out, "data.frame")
  expect_false("data.table" %in% class(out))
  expect_equal(getOption("timeout"), 60)
})

test_that("rds_from_url reads a local file", {
  src <- tempfile(fileext = ".rds")
  on.exit(unlink(src), add = TRUE)
  saveRDS(data.frame(x = 1:2), src, compress = FALSE)
  path <- normalizePath(src, winslash = "/")
  url <- paste0("file://", if (!startsWith(path, "/")) "/", path)
  expect_equal(.read_rds_url(url), data.frame(x = 1:2))
  expect_equal(rds_from_url(url)$x, 1:2)
})

test_that("an .rds whose columns came back short warns about arrow and is dropped", {
  # What readRDS() returns without arrow for an .rds holding arrow ALTREP
  # strings: the character column is zero-length, the frame still has 3 rows.
  broken <- structure(
    list(team_id = character(0), season = 2024:2026),
    class = "data.frame", row.names = c(NA, -3L)
  )
  # readRDS() also warns once per unreadable value; only the one warning that
  # names the file is passed on.
  local_mocked_bindings(
    .read_release_asset = function(url, read) {
      warning("cannot unserialize ALTVEC object of class 'x' from package 'arrow'")
      warning("cannot unserialize ALTVEC object of class 'x' from package 'arrow'")
      broken
    },
    is_installed = function(pkg) FALSE
  )
  ws <- list()
  out <- withCallingHandlers(
    rds_from_url("https://x/ncaa_baseball_teams_2024.rds"),
    warning = function(w) {
      ws[[length(ws) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  expect_length(ws, 1L)
  expect_s3_class(ws[[1]], "baseballr_rds_incomplete")
  expect_match(conditionMessage(ws[[1]]), "ncaa_baseball_teams_2024.rds")
  expect_match(conditionMessage(ws[[1]]), "install.packages(\"arrow\")", fixed = TRUE)
  expect_match(conditionMessage(ws[[1]]), "cannot unserialize ALTVEC", fixed = TRUE)
  expect_equal(nrow(out), 0L)
  expect_s3_class(out, "data.table")
})

test_that("the short-column warning gives no install hint when arrow is installed", {
  broken <- structure(list(a = character(0)), class = "data.frame", row.names = c(NA, -2L))
  local_mocked_bindings(
    .read_release_asset = function(url, read) broken,
    is_installed = function(pkg) TRUE
  )
  expect_warning(out <- rds_from_url("https://x/a_2024.rds"), class = "baseballr_rds_incomplete")
  msg <- tryCatch(rds_from_url("https://x/a_2024.rds"), warning = conditionMessage)
  expect_false(grepl("install.packages", msg, fixed = TRUE))
})

test_that("a quoted read warning with braces does not break the short-column warning", {
  broken <- structure(list(a = character(0)), class = "data.frame", row.names = c(NA, -2L))
  local_mocked_bindings(.read_release_asset = function(url, read) {
    warning("odd {text} from the reader")
    broken
  })
  expect_warning(
    rds_from_url("https://x/a_2024.rds"),
    "odd {text} from the reader", fixed = TRUE, class = "baseballr_rds_incomplete"
  )
})

test_that("a complete file's read warnings are still passed on", {
  local_mocked_bindings(.read_release_asset = function(url, read) {
    warning("a note from the reader")
    data.frame(x = 1:2)
  })
  expect_warning(out <- rds_from_url("https://x/a_2024.rds"), "a note from the reader")
  expect_equal(out$x, 1:2)
})

test_that("complete frames of every column shape pass the column check", {
  expect_true(.rds_columns_complete(data.frame(x = 1:2, y = c("a", "b"))))
  lc <- data.frame(x = 1:2)
  lc$l <- list(1:3, NULL)
  expect_true(.rds_columns_complete(lc))
  mc <- data.frame(x = 1:3)
  mc$m <- matrix(1:6, nrow = 3)
  expect_true(.rds_columns_complete(mc))
  dc <- data.frame(x = 1:3)
  dc$d <- data.frame(a = 1:3, b = 4:6)
  expect_true(.rds_columns_complete(dc))
  expect_true(.rds_columns_complete(data.frame(x = integer())))
  expect_true(.rds_columns_complete(data.frame(row.names = 1:3)))
  expect_true(.rds_columns_complete(list(a = 1)))
})

test_that("a group loader retries a failed csv read", {
  calls <- 0L
  local_mocked_bindings(csv_from_url = function(input, ...) {
    calls <<- calls + 1L
    if (calls == 1L) stop("Timeout of 150 seconds was reached")
    data.table::fread(text = "league,group_id,level,first_season,last_season,notes
mlb,mlb:al,league,1901,,x", ...)
  })
  expect_no_warning(x <- load_mlb_groups())
  expect_equal(calls, 2L)
  expect_equal(nrow(x), 1L)
  expect_s3_class(x, "baseballr_data")
})

test_that("a group loader warns with the url when the csv keeps failing", {
  local_mocked_bindings(csv_from_url = function(input, ...) stop("Timeout of 150 seconds was reached"))
  expect_warning(x <- load_mlb_groups(), "mlb_groups.csv", fixed = TRUE)
  expect_equal(nrow(x), 0L)
})

test_that("chadwick_player_lu retries a register file and keeps the rest", {
  calls <- 0L
  local_mocked_bindings(
    csv_from_url = function(input, ...) {
      calls <<- calls + 1L
      if (endsWith(input, "people-a.csv") && calls <= 11L) {
        stop("cannot open URL: Timeout of 150 seconds was reached")
      }
      if (endsWith(input, "people-f.csv")) stop("persistent failure")
      data.table::data.table(key_person = basename(input))
    }
  )
  expect_warning(x <- chadwick_player_lu(), "people-f.csv", fixed = TRUE)
  expect_equal(nrow(x), 15L)
  expect_true("people-a.csv" %in% x$key_person)
  expect_false("people-f.csv" %in% x$key_person)
  expect_s3_class(x, "baseballr_data")
})

test_that("chadwick_player_lu errors when no register file downloads", {
  local_mocked_bindings(csv_from_url = function(input, ...) {
    warning("cannot open URL: HTTP status was '404 Not Found'")
    stop("cannot open the connection")
  })
  expect_error(
    suppressWarnings(chadwick_player_lu()),
    "Could not download any Chadwick register file"
  )
})
