# R-vs-Py parity for every release loader baseballr shares with
# sportsdataverse-py. fixtures/loader_parity/sdvpy_loader_schemas.json is
# sportsdataverse-py's output for one pinned season of each (row count, and
# each column's name and polars dtype, in order), recorded from the live
# releases by data-raw/parity_loader_schemas.py; see the README beside it.
# sdv-py reads each release's .parquet, baseballr its .rds (or .csv for the
# sdv-reference-data tables), so the live tests check that the two files and
# the two loaders agree: same columns in the same order, matching types, same
# row count.

parity_fixture <- function() {
  jsonlite::fromJSON(test_path("fixtures", "loader_parity", "sdvpy_loader_schemas.json"),
                     simplifyVector = FALSE)
}

# polars dtype -> the R type a baseballr loader should return for it
py_to_r_type <- function(dtype) {
  if (grepl("^U?Int[0-9]+$", dtype)) return("integer")
  if (grepl("^Float[0-9]+$", dtype)) return("double")
  if (grepl("^List", dtype)) return("list")
  switch(dtype, String = "character", Boolean = "logical", NA_character_)
}

r_type <- function(x) if (is.list(x)) "list" else typeof(x)

# Known release divergences, each pinned so the test fails once it is fixed.
# mlb_expected_stats: the 2015-2025 .parquet were rewritten on 2026-10-11
# without `woba` and `ba`; the .rds (and .csv) still date from 2026-09-03 and
# carry them (sportsdataverse-data release mlb_hitting_models).
known_r_only <- list(load_mlb_expected_stats = c("woba", "ba"))

# Same name, different dataset: baseballr's load_ncaa_baseball_teams() takes
# no season and reads the legacy all-years lookup
# (baseballr-data/ncaa/teams_info/ncaa_team_lookup.rds), not the per-season
# ncaa_baseball_teams release sdv-py reads. Not compared until that changes.
not_same_asset <- "load_ncaa_baseball_teams"

test_that("the parity fixture covers the shared loaders with a type map for every dtype", {
  skip_on_cran()
  fx <- parity_fixture()
  expect_match(fx$sdvpy_commit, "^[0-9a-f]{7,40}$")
  loaders <- vapply(fx$loaders, `[[`, "", "r")
  expect_false(anyDuplicated(loaders) > 0)
  exported <- getNamespaceExports("baseballr")
  expect_in(loaders, exported)
  # every baseballr release loader sdv-py has a twin for is in the fixture
  expect_in(c("load_mlb_pbp", "load_mlb_pitches", "load_mlb_runners", "load_mlb_schedule",
              "load_mlb_statcast", "load_mlb_team_aliases", "load_mlb_leverage_index",
              "load_ncaa_baseball_games", "load_ncaa_baseball_linescore",
              "load_ncaa_baseball_player_stats", "load_ncaa_baseball_rosters",
              "load_ncaa_baseball_situational_stats", "load_ncaa_baseball_team_stats",
              "load_mlb_park_dimensions", "load_mlb_groups", "load_ncaa_baseball_groups"),
            loaders)
  dtypes <- unlist(lapply(fx$loaders, function(e) vapply(e$columns, `[[`, "", 2)))
  expect_false(anyNA(vapply(unique(dtypes), py_to_r_type, "")))
  for (e in fx$loaders) expect_gt(e$n_rows, 0)
})

test_that("the csv contracts baseballr reads with match sportsdataverse-py's columns and types", {
  skip_on_cran()
  # The sdv-reference-data tables are read with fixed column classes, so this
  # needs no download: those classes against sdv-py's output.
  contracts <- list(
    load_mlb_groups = .groups_col_classes$groups,
    load_mlb_group_seasons = .groups_col_classes$group_seasons,
    load_mlb_group_aliases = .groups_col_classes$group_aliases,
    load_mlb_team_group_seasons = .groups_col_classes$team_group_seasons,
    load_mlb_team_aliases = .groups_col_classes$team_aliases,
    load_ncaa_baseball_groups = .groups_col_classes$groups,
    load_ncaa_baseball_group_seasons = .groups_col_classes$group_seasons,
    load_ncaa_baseball_group_aliases = .groups_col_classes$group_aliases,
    load_ncaa_baseball_team_group_seasons = .groups_col_classes$team_group_seasons,
    load_mlb_park_dimensions = .park_dimensions_col_classes
  )
  r_class_type <- c(character = "character", integer = "integer", numeric = "double", logical = "logical")
  fx <- parity_fixture()
  for (e in fx$loaders) {
    cols <- contracts[[e$r]]
    if (is.null(cols)) next
    py_names <- vapply(e$columns, `[[`, "", 1)
    py_types <- vapply(vapply(e$columns, `[[`, "", 2), py_to_r_type, "")
    expect_equal(names(cols), py_names, info = e$r)
    expect_equal(unname(r_class_type[cols]), unname(py_types), info = e$r)
  }
})

for (e in Filter(function(e) !e$r %in% not_same_asset, parity_fixture()$loaders)) local({
  e <- e
  label <- if (is.null(e$season)) e$r else paste0(e$r, "(", e$season, ")")
  test_that(paste("live parity with sportsdataverse-py:", label), {
    skip_on_cran()
    skip_load_test()
    skip_if_offline("github.com")
    fn <- getExportedValue("baseballr", e$r)
    x <- if (is.null(e$season)) fn() else fn(seasons = e$season)

    py_names <- vapply(e$columns, `[[`, "", 1)
    py_types <- vapply(vapply(e$columns, `[[`, "", 2), py_to_r_type, "")
    names(py_types) <- py_names
    extra <- known_r_only[[e$r]] %||% character()

    expect_s3_class(x, "baseballr_data")
    expect_equal(nrow(x), e$n_rows, info = label)
    expect_equal(setdiff(colnames(x), extra), py_names, info = label)
    expect_equal(intersect(extra, colnames(x)), extra, info = label)
    r_types <- vapply(as.list(x)[py_names], r_type, "")
    expect_equal(r_types, py_types, info = label)
  })
})
