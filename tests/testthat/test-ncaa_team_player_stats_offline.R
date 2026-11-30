# Since late 2026 stats.ncaa.org answers its data pages (here the roster page
# .ncaa_resolve_season_team_id() reads) by redirecting to /stats_terms, a form
# a visitor must tick "I agree" on before any statistics are served (#442).
# fixtures/ncaa_stats_terms/stats_terms.html is that page as served on
# 2026-11-29 for https://stats.ncaa.org/team/234/roster/16840, trimmed to the
# terms card, with the session-bound form tokens replaced by "REDACTED".

# Answers every request with the recorded terms page (httr2 reports the final
# url after the redirect) and returns the urls that were requested.
local_ncaa_terms_wall <- function(env = parent.frame()) {
  testthat::skip_if_not(
    exists("local_mocked_responses", envir = asNamespace("httr2")),
    "httr2 >= 1.1.0 is needed to replay recorded responses"
  )
  requested <- new.env()
  requested$urls <- character()
  path <- testthat::test_path("fixtures", "ncaa_stats_terms", "stats_terms.html")
  httr2::local_mocked_responses(function(req) {
    requested$urls <- c(requested$urls, req$url)
    httr2::response(
      status_code = 200L,
      url = "https://stats.ncaa.org/stats_terms",
      headers = list(`Content-Type` = "text/html; charset=utf-8"),
      body = readBin(path, "raw", file.size(path))
    )
  }, env = env)
  testthat::local_mocked_bindings(
    load_ncaa_baseball_season_ids = function(...) {
      data.frame(season = 2025, id = 16840, batting_id = 15687,
                 pitching_id = 15688, fielding_id = 15689)
    },
    .env = env
  )
  requested
}

test_that("ncaa_team_player_stats() errors on the stats.ncaa.org terms page instead of requesting an NA team id", {
  skip_on_cran()
  requested <- local_ncaa_terms_wall()
  expect_error(
    ncaa_team_player_stats(team_id = 234, year = 2025, type = "batting"),
    "Terms and Conditions",
    class = "baseballr_ncaa_terms_error"
  )
  expect_identical(requested$urls, "https://stats.ncaa.org/team/234/roster/16840")
})

test_that(".ncaa_resolve_season_team_id() refuses a missing season id without a request", {
  expect_error(.ncaa_resolve_season_team_id(234, NA), class = "baseballr_error")
  expect_error(.ncaa_resolve_season_team_id(234, integer()), class = "baseballr_error")
})
