# FanGraphs sends some columns with no value for any player (e.g. `Scp`, or the
# PITCHf/x eephus and screwball columns in a season nobody is credited with
# one). Those columns are documented, so the wrappers must keep them, as NA,
# instead of losing them while the response is parsed. The rows below are
# hand-built to exercise that parsing step only; they are not FanGraphs data.

fg_payload <- function(json) function(url) jsonlite::fromJSON(json, simplifyVector = TRUE)

test_that("player leaderboards keep a column that is empty for every row", {
  skip_on_cran()
  local_mocked_bindings(fg_api_call = fg_payload('{"data":[
    {"Season":2023,"PlayerName":"A","playerid":1,"G":10,"Scp":null,"pfxEP%":null,"pfxwEP/C":null},
    {"Season":2023,"PlayerName":"B","playerid":2,"G":null,"Scp":null,"pfxEP%":null,"pfxwEP/C":null}]}'))
  for (fn in list(fg_batter_leaders, fg_pitcher_leaders, fg_fielder_leaders)) {
    x <- fn(startseason = 2023, endseason = 2023)
    expect_s3_class(x, "baseballr_data")
    expect_equal(nrow(x), 2)
    expect_in(c("Scp", "pfx_EP_pct", "pfx_wEP_C"), colnames(x))
    expect_true(all(is.na(x$Scp)))
    expect_equal(x$G, c(10L, NA))
  }
})

test_that("team leaderboards keep a column that is empty for every row", {
  skip_on_cran()
  local_mocked_bindings(fg_api_call = fg_payload('{"data":[
    {"Season":2023,"TeamName":"AAA","TeamNameAbb":"AAA","AgeR":"20 - 30","wRC+":100,"-WPA":-1.5,"+WPA":1.5,
     "FB%1":0.5,"Start-IP":10,"Relief-IP":5,"Scp":null,"pfxEP%":null},
    {"Season":2023,"TeamName":"BBB","TeamNameAbb":"BBB","AgeR":"20 - 31","wRC+":90,"-WPA":-2.5,"+WPA":2.5,
     "FB%1":0.4,"Start-IP":11,"Relief-IP":6,"Scp":null,"pfxEP%":null}]}'))
  for (fn in list(fg_team_batter, fg_team_pitcher, fg_team_fielder)) {
    x <- fn(startseason = 2023, endseason = 2023)
    expect_s3_class(x, "baseballr_data")
    expect_equal(nrow(x), 2)
    expect_in(c("Scp", "pfx_EP_pct"), colnames(x))
    expect_true(all(is.na(x$Scp)))
  }
})
