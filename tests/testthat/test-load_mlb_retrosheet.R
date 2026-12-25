# Offline tests read parquet files written here from rows copied verbatim out of
# the published mlb_retrosheet files; the last tests are gated live calls.
#
# The information used here was obtained free of charge from and is copyrighted
# by Retrosheet. Interested parties may contact Retrosheet at
# "www.retrosheet.org".

retrosheet_rows <- function(url) {
  switch(
    sub(".*/retrosheet_(.*)[.]parquet$", "\\1", url),
    batting_1871 = data.frame(
      gid = "FW1187105040", id = c("whitd102", "kimbg101"), team = "CL1",
      stattype = "value", b_pa = 4L, b_iw = NA_integer_, season = 1871L
    ),
    batting_2024 = data.frame(
      gid = "NYA202404050", id = c("sprig001", "guerv002"), team = "TOR",
      stattype = "value", b_pa = 5L, b_iw = 0L, season = 2024L
    ),
    coaches = data.frame(
      id = c("altrn101", "bakeb101", "abree801"), year = c(1950L, 1950L, 2024L),
      team = c("WS1", "CHN", "ATL"), role = c(NA, NA, "Bullpen")
    ),
    subsets = data.frame(
      subset = c("nohitters", "cycles"), gid = c("BRO195605120", "BAL202406300"),
      season = c(1956L, 2024L)
    ),
    umpires = data.frame(id = c("abbec101", "abbof101"), lastname = c("Abbey", "Abbott")),
    stop("HTTP status was '404 Not Found'")
  )
}

parquet_bytes <- function(x) {
  sink <- arrow::BufferOutputStream$create()
  arrow::write_parquet(x, sink)
  as.raw(sink$finish())
}

# Serves the rows above, and records the urls asked for in `seen`.
local_retrosheet <- function(env = parent.frame()) {
  local_mocked_bindings(
    .read_parquet_url = function(url) {
      env$seen <- c(env$seen, url)
      .parquet_to_frame(parquet_bytes(retrosheet_rows(url)))
    },
    most_recent_mlb_season = function() 2026,
    .env = env
  )
}

url_of <- function(file) {
  paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_retrosheet/retrosheet_", file, ".parquet"
  )
}

test_that("load_mlb_retrosheet() stacks one file per season", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  seen <- character()
  local_retrosheet()
  x <- load_mlb_retrosheet("batting", seasons = c(1871, 2024, 2024))
  expect_identical(seen, url_of(c("batting_1871", "batting_2024")))
  expect_s3_class(x, "baseballr_data")
  expect_match(attr(x, "baseballr_type"), "copyrighted by Retrosheet, www.retrosheet.org", fixed = TRUE)
  want <- rbind(retrosheet_rows(url_of("batting_1871")), retrosheet_rows(url_of("batting_2024")))
  expect_identical(as.data.frame(x), want, ignore_attr = TRUE)
})

test_that("load_mlb_retrosheet() filters a one-file table by its season column", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  seen <- character()
  local_retrosheet()
  expect_equal(nrow(load_mlb_retrosheet("coaches")), 3L)
  expect_equal(nrow(load_mlb_retrosheet("coaches", seasons = TRUE)), 3L)
  expect_identical(load_mlb_retrosheet("coaches", seasons = 1950)$id, c("altrn101", "bakeb101"))
  expect_identical(load_mlb_retrosheet("subsets", seasons = 2024)$subset, "cycles")
  expect_identical(unique(seen), url_of(c("coaches", "subsets")))
  expect_warning(x <- load_mlb_retrosheet("subsets", seasons = c(1956, 1957)), "no rows for 1957")
  expect_identical(x$subset, "nohitters")
})

test_that("load_mlb_retrosheet() refuses a bad request before reading anything", {
  skip_on_cran()
  local_mocked_bindings(.read_parquet_url = function(url) stop("no download expected"))
  expect_error(load_mlb_retrosheet(), "table")
  expect_error(load_mlb_retrosheet("box_scores"), "must be one of")
  expect_error(load_mlb_retrosheet("plays"), "seasons. is required")
  expect_error(load_mlb_retrosheet("batting", seasons = 1890), "no .batting. table for 1890")
  expect_error(load_mlb_retrosheet("plays", seasons = 1900:1902), "1901 and 1902")
  expect_error(load_mlb_retrosheet("umpires", seasons = 2024), "no season column")
  expect_error(load_mlb_retrosheet("games", seasons = "2024"), "vector of years")
  expect_error(load_mlb_retrosheet("batting", seasons = NA_real_), "vector of years")
  expect_error(load_mlb_retrosheet("batting", 2024, year = 2024), "must be empty")
})

test_that("the published seasons skip the years Retrosheet has no files for", {
  skip_on_cran()
  local_mocked_bindings(most_recent_mlb_season = function() 2026)
  expect_length(.retrosheet_seasons("batting"), 137L)
  expect_length(.retrosheet_seasons("plays"), 124L)
  expect_identical(.retrosheet_seasons("plays")[1:3], c(1900L, 1903L, 1905L))
})

test_that("a Retrosheet file that cannot be read gives a warning and keeps the other seasons", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  seen <- character()
  local_retrosheet()
  expect_warning(x <- load_mlb_retrosheet("batting", 2024:2025), "batting_2025.parquet")
  expect_identical(unique(x$season), 2024L)
  expect_warning(x <- load_mlb_retrosheet("rosters", 2024), "rosters.parquet")
  expect_s3_class(x, "baseballr_data")
  expect_equal(nrow(x), 0L)
})

test_that("load_mlb_retrosheet() writes to a database season by season", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("DBI")
  seen <- character()
  written <- list()
  local_retrosheet()
  local_mocked_bindings(
    dbWriteTable = function(conn, name, value, ..., append = FALSE) {
      written[[length(written) + 1L]] <<- list(name = name, season = value$season, append = append)
    },
    .package = "DBI"
  )
  expect_null(load_mlb_retrosheet("batting", c(1871, 2024), dbConnection = "con", tablename = "b"))
  expect_identical(written, list(
    list(name = "b", season = c(1871L, 1871L), append = TRUE),
    list(name = "b", season = c(2024L, 2024L), append = TRUE)
  ))
})

test_that("every Retrosheet table is documented", {
  skip_on_cran()
  path <- test_path("..", "..", "man", "load_mlb_retrosheet.Rd")
  skip_if_not(file.exists(path), "man/ is not in an installed package")
  text <- paste(readLines(path), collapse = "\n")
  for (t in c(.retrosheet_season_tables, names(.retrosheet_tables))) {
    expect_match(text, paste0("\\code{", t, "} \\tab"), fixed = TRUE)
  }
  expect_match(gsub("\\s+", " ", text), paste(
    "The information used here was obtained free of charge from and is copyrighted by",
    "Retrosheet. Interested parties may contact Retrosheet at \"www.retrosheet.org\"."
  ), fixed = TRUE)
})

test_that("load_mlb_retrosheet() live: every one-file table loads with its season column", {
  skip_load_test()
  skip_on_cran()
  skip_if_not_installed("arrow")
  for (t in names(.retrosheet_tables)) {
    x <- load_mlb_retrosheet(t)
    expect_gt(nrow(x), 250)
    column <- .retrosheet_tables[[t]]
    if (is.na(column)) {
      expect_false(any(c("season", "year") %in% names(x)), info = t)
    } else {
      expect_type(x[[column]], "integer")
    }
  }
})

test_that("load_mlb_retrosheet() live: known season totals", {
  skip_load_test()
  skip_on_cran()
  skip_if_not_installed("arrow")
  # Aaron Judge, 2024: 58 home runs in the regular season
  x <- load_mlb_retrosheet("batting", 2024)
  judge <- x[x$id == "judga001" & x$gametype == "regular" & x$stattype == "value", ]
  expect_equal(sum(judge$b_hr), 58)
  # the first seasons with files, and one with a second account of some games
  expect_equal(unique(load_mlb_retrosheet("plays", 1900)$season), 1900L)
  expect_in(c("value", "official"), load_mlb_retrosheet("pitching", 1926)$stattype)
  logs <- load_mlb_retrosheet("game_logs", 1880)
  expect_gt(nrow(logs), 300)
})
