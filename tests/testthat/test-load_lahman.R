# Offline tests read a parquet file written here from rows copied verbatim out
# of the published mlb_lahman files; the last tests are gated live calls.

# batting.parquet, seven of its columns: a National Association season (lg_id
# "NA"), Hank Aaron's 1954 and Babe Ruth's 1918
batting_rows <- function() {
  data.frame(
    player_id = c("abercda01", "aaronha01", "ruthba01"),
    year_id = c(1871L, 1954L, 1918L),
    stint = c(1L, 1L, 1L),
    team_id = c("TRO", "ML1", "BOS"),
    lg_id = c("NA", "NL", "AL"),
    hr = c(0L, 13L, 11L),
    ibb = c(NA, NA, NA_integer_)
  )
}

parquet_bytes <- function(x) {
  sink <- arrow::BufferOutputStream$create()
  arrow::write_parquet(x, sink)
  as.raw(sink$finish())
}

test_that("load_lahman() reads the table's file and keeps types, NA leagues and missing values", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  seen <- character()
  local_mocked_bindings(.read_parquet_url = function(url) {
    seen <<- c(seen, url)
    .parquet_to_frame(parquet_bytes(batting_rows()))
  })
  x <- load_lahman("batting")

  expect_identical(seen, paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_lahman/batting.parquet"
  ))
  expect_s3_class(x, "baseballr_data")
  expect_match(attr(x, "baseballr_type"), "SABR, CC BY-SA 3.0", fixed = TRUE)
  expect_identical(as.data.frame(x), batting_rows(), ignore_attr = TRUE)
  # the National Association is a league, not a missing value
  expect_identical(x$lg_id[1], "NA")
  expect_type(x$ibb, "integer")
})

test_that(".parquet_to_frame() returns plain vectors that an .rds can hold", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  x <- .parquet_to_frame(parquet_bytes(batting_rows()))
  expect_length(grepRaw("arrow::array_", serialize(x, NULL), fixed = TRUE), 0L)
})

test_that(".read_parquet_url() reads a whole file from a url", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  # larger than the 1 MB the reader takes at a time
  big <- data.frame(id = seq_len(400000L), x = sin(seq_len(400000L)))
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  writeBin(parquet_bytes(big), path)
  expect_gt(file.size(path), 2^20)
  expect_identical(.read_parquet_url(paste0("file://", path)), big)
})

test_that("load_lahman() refuses an unknown table and names the choices", {
  skip_on_cran()
  local_mocked_bindings(.read_parquet_url = function(url) stop("no download expected"))
  expect_error(load_lahman("Batting"), "must be one of")
  expect_error(load_lahman(), "table")
  expect_error(load_lahman(c("batting", "pitching")), "table")
  # an unused argument is an error, not ignored
  expect_error(load_lahman("batting", seasons = 2024), "must be empty")
})

test_that("a file that cannot be read gives a warning and an empty tibble", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  local_mocked_bindings(.read_parquet_url = function(url) {
    stop("HTTP status was '404 Not Found'")
  })
  expect_warning(x <- load_lahman("people"), "people.parquet")
  expect_s3_class(x, "baseballr_data")
  expect_equal(nrow(x), 0)
})

test_that("load_lahman() writes to a database", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("DBI")
  written <- NULL
  local_mocked_bindings(.read_parquet_url = function(url) batting_rows())
  local_mocked_bindings(
    dbWriteTable = function(conn, name, value, ...) written <<- list(name = name, value = value),
    .package = "DBI"
  )
  expect_null(load_lahman("batting", dbConnection = "con", tablename = "lahman_batting"))
  expect_identical(written$name, "lahman_batting")
  expect_identical(written$value, batting_rows())
})

test_that("every table is documented", {
  skip_on_cran()
  expect_length(.lahman_tables, 27L)
  expect_false(anyDuplicated(.lahman_tables) > 0)
  path <- test_path("..", "..", "man", "load_lahman.Rd")
  skip_if_not(file.exists(path), "man/ is not in an installed package")
  text <- paste(readLines(path), collapse = "\n")
  for (t in .lahman_tables) expect_match(text, paste0("\\code{", t, "}"), fixed = TRUE)
})

test_that("load_lahman() live: every table loads", {
  skip_on_cran()
  skip_load_test()
  skip_if_not_installed("arrow")
  for (t in .lahman_tables) {
    x <- load_lahman(t)
    expect_gt(nrow(x), 50)
    expect_true(all(vapply(x, function(col) {
      is.character(col) || is.numeric(col) || is.logical(col) || inherits(col, "Date")
    }, logical(1))), info = t)
  }
})

test_that("load_lahman() live: known career and season totals", {
  skip_on_cran()
  skip_load_test()
  skip_if_not_installed("arrow")
  batting <- load_lahman("batting")
  hr <- function(id) sum(batting$hr[batting$player_id == id], na.rm = TRUE)
  expect_equal(hr("aaronha01"), 755)
  expect_equal(hr("ruthba01"), 714)
  expect_equal(hr("bondsba01"), 762)
  expect_true(all(1871:2025 %in% batting$year_id))
  expect_false(anyNA(batting$lg_id))

  people <- load_lahman("people")
  aaron <- people[people$player_id == "aaronha01", ]
  expect_equal(aaron$retro_id, "aaroh101")
  expect_equal(aaron$debut, as.Date("1954-04-13"))
})
