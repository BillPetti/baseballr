# ESPN's core API lists venues, seasons, players and leaders as `$ref` links. The
# functions read the record behind each link: recorded ESPN responses, and what
# happens when a link fails.

link_json <- function(body, status = 200L, headers = list()) {
  httr2::response(
    status_code = status, headers = c(list(`Content-Type` = "application/json"), headers),
    body = charToRaw(body)
  )
}
two_venues <- '{"pageCount": 1, "items": [{"$ref": "http://x.test/venues/1"}, {"$ref": "http://x.test/venues/2"}]}'

test_that("venues, players and leaders carry the names ESPN keeps behind the links", {
  skip_on_cran()
  local_http_fixtures()
  venues <- suppressMessages(espn_mlb_venues())
  expect_identical(venues$full_name[1:2], c("Oriole Park at Camden Yards", "Fenway Park"))
  expect_identical(venues$address_city[1:2], c("Baltimore", "Boston"))
  expect_identical(venues$indoor[1:2], c(FALSE, FALSE))
  expect_match(venues$images_url[1], "^https://")

  players <- suppressMessages(espn_mlb_athletes_index(season = 2024, limit = 5))
  expect_identical(nrow(players), 5L)
  expect_false(anyNA(players$full_name))
  expect_false(anyNA(players$position))
  expect_false(anyNA(players$status))
  expect_match(players$team_id, "^[0-9]+$")
  expect_identical(players$link, players$ref_url)

  leaders <- suppressMessages(espn_mlb_leaders(season = 2024, season_type = 2))
  expect_false(anyNA(leaders$athlete_name))
  expect_false(anyNA(leaders$team_abbrev))
  # the 2024 batting average leaders
  average <- leaders[leaders$category == "avg", ]
  expect_identical(average$athlete_name[1:2], c("Bobby Witt Jr.", "Vladimir Guerrero Jr."))
  expect_identical(average$team_abbrev[1:2], c("KC", "TOR"))
  expect_identical(average$rank, seq_len(nrow(average)))
})

test_that("a link that fails leaves NA in its row, and one message names the cause", {
  skip_on_cran()
  httr2::local_mocked_responses(function(req) {
    if (grepl("/venues/2", req$url)) return(link_json('{"message": "gone"}', 404L))
    if (grepl("/venues/1", req$url)) return(link_json('{"fullName": "First", "indoor": true}'))
    link_json(two_venues)
  })
  expect_message(venues <- espn_mlb_venues(), "1 of 2 venue lookups failed.*HTTP 404")
  expect_identical(venues$venue_id, c("1", "2"))
  expect_identical(venues$full_name, c("First", NA))
  expect_identical(venues$name, c("First", NA))
  expect_identical(venues$indoor, c(TRUE, NA))
})

test_that("a link that fails in passing is tried again, three times in all", {
  skip_on_cran()
  waits <- 0L
  local_mocked_bindings(.espn_wait = function(...) waits <<- waits + 1L)
  tries <- 0L
  httr2::local_mocked_responses(function(req) {
    if (!grepl("/seasons/", req$url)) {
      return(link_json('{"pageCount": 1, "items": [{"$ref": "http://x.test/seasons/2025"}]}'))
    }
    tries <<- tries + 1L
    if (tries < 3L) link_json("{}", c(429L, 500L)[tries]) else link_json('{"displayName": "2025"}')
  })
  expect_identical(espn_mlb_seasons()$display_name, "2025")
  expect_identical(c(tries, waits), c(3L, 2L))
})

test_that("every page of a list is read, each link once, up to the limit", {
  asked <- character()
  httr2::local_mocked_responses(function(req) {
    asked <<- c(asked, req$url)
    page <- sub(".*page=", "", req$url)
    link_json(sprintf(
      '{"pageCount": 3, "items": [{"$ref": "http://x.test/a/%s"}, {"$ref": "http://x.test/a/9"}]}', page
    ))
  })
  expect_identical(.espn_core_links("https://x.test/a"), paste0("http://x.test/a/", c(1, 9, 2, 3)))
  expect_length(asked, 3L)
  asked <- character()
  expect_identical(.espn_core_links("https://x.test/a", limit = 1), "http://x.test/a/1")
  expect_length(asked, 1L)
})

test_that("a list with nothing in it gives no rows", {
  skip_on_cran()
  httr2::local_mocked_responses(function(req) link_json('{"pageCount": 0, "items": []}'))
  expect_identical(nrow(suppressMessages(espn_college_baseball_athletes_index(season = 2025))), 0L)
  expect_identical(nrow(espn_mlb_venues()), 0L)
  httr2::local_mocked_responses(function(req) link_json('{"categories": []}'))
  expect_identical(nrow(espn_mlb_leaders(season = 2025)), 0L)
})

test_that(".espn_wait() takes Retry-After, at most a minute", {
  slept <- NULL
  local_mocked_bindings(Sys.sleep = function(time) slept <<- time, .package = "base")
  .espn_wait(1L, list(link_json("{}", 429L, list(`Retry-After` = "30"))))
  expect_equal(slept, 30)
  .espn_wait(1L, list(link_json("{}", 429L, list(`Retry-After` = "900"))))
  expect_equal(slept, 60)
  .espn_wait(1L, list(simpleError("no answer")))
  expect_true(slept >= 1 && slept <= 3)
})
