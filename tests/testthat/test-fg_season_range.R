# FanGraphs reads a range of seasons as `season` = the last one and `season1` = the
# first, as in its own leaderboard links (`season=2010&season1=2000`).

test_that("every leaderboard sends the last season as season and the first as season1", {
  skip_on_cran()
  for (name in c("fg_batter_leaders", "fg_pitcher_leaders", "fg_fielder_leaders",
                 "fg_team_batter", "fg_team_pitcher", "fg_team_fielder")) {
    url <- NULL
    local_mocked_bindings(fg_api_call = function(u) {
      url <<- u
      stop("no request in this test")
    })
    suppressMessages(get(name)(startseason = 2021, endseason = 2023))
    sent <- httr2::url_parse(url)$query
    expect_identical(sent$season, "2023", info = name)
    expect_identical(sent$season1, "2021", info = name)
  }
})
