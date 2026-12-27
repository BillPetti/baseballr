# Offline tests stub csv_from_url() with rows copied verbatim from the published
# mlb_parks release csv; the last test is the gated live smoke call.

test_that("load_mlb_park_dimensions reads the season-less file with contract dtypes", {
  skip_on_cran()
  seen <- character()
  local_mocked_bindings(csv_from_url = function(input, ...) {
    seen <<- c(seen, input)
    data.table::fread(text = paste(
      "league,season,venue_id,venue_name,retro_park_id,left_line_ft,left_ft,left_center_ft,center_ft,right_center_ft,right_ft,right_line_ft,capacity,turf_type,roof_type,azimuth_deg,elevation_ft,latitude,longitude,notes",
      "mlb,2025,3,Fenway Park,BOS07,310,379,390,420,380,,302,37755,Grass,Open,45.0,21,42.346456,-71.097441,",
      "mlb,2013,2680,Petco Park,SAN02,336,,386,396,391,,322,42524,Grass,Open,0.0,23,32.707861,-117.157278,\"curated left_line_ft 334 -> 336, left_ft 367 -> null\"",
      sep = "\n"
    ), ...)
  })
  x <- load_mlb_park_dimensions()

  expect_equal(seen, paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_parks/mlb_park_dimensions.csv"
  ))
  expect_s3_class(x, "baseballr_data")
  expect_equal(colnames(x), names(.park_dimensions_col_classes))
  expect_type(x$venue_id, "integer")
  expect_equal(x$venue_id, c(3L, 2680L))
  expect_type(x$center_ft, "integer")
  expect_true(is.na(x$right_ft[1]))
  expect_type(x$azimuth_deg, "double")
  expect_true(is.na(x$notes[1]))
  expect_match(x$notes[2], "curated left_line_ft", fixed = TRUE)
})

test_that("load_mlb_park_dimensions warns and returns the contract columns on failure", {
  skip_on_cran()
  local_mocked_bindings(csv_from_url = function(...) stop("HTTP status was '404 Not Found'"))
  expect_warning(x <- load_mlb_park_dimensions(), "404")
  expect_equal(nrow(x), 0)
  expect_equal(colnames(x), names(.park_dimensions_col_classes))
})

test_that("load_mlb_park_dimensions live: Fenway Park 2025 fences", {
  skip_on_cran()
  skip_load_test()
  x <- load_mlb_park_dimensions()
  expect_gt(nrow(x), 0)
  fenway <- x[x$venue_id == 3L & x$season == 2025L, ]
  expect_equal(nrow(fenway), 1)
  expect_equal(fenway$venue_name, "Fenway Park")
  expect_equal(
    c(fenway$left_line_ft, fenway$center_ft, fenway$right_line_ft),
    c(310L, 420L, 302L)
  )
})

test_that("load_mlb_park_outlines reads the season-less file with contract dtypes", {
  skip_on_cran()
  seen <- character()
  local_mocked_bindings(csv_from_url = function(input, ...) {
    seen <<- c(seen, input)
    data.table::fread(text = paste(
      "league,venue_id,valid_from,valid_to,bearing_deg,distance_ft,x_ft,y_ft,returns,survey,surveyed_on,left_pole_ft,right_pole_ft,home_latitude,home_longitude,azimuth_deg",
      "mlb,3,2001,2026,-45.0,313.4,-221.6,221.6,2,MA_NE_CMGP_Sandy_Z19_A1_2015,2013-12-08,,303.3,42.3462324,-71.0977671,44.16",
      "mlb,1,2017,2026,-37.5,363.5,-221.3,288.4,0,CA_SoCal_Wildfires_B1_2018,2018-08-12,333.7,334.1,33.7999164,-117.8831543,44.28",
      sep = "\n"
    ), ...)
  })
  x <- load_mlb_park_outlines()

  expect_equal(seen, paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "mlb_parks/mlb_park_outlines.csv"
  ))
  expect_s3_class(x, "baseballr_data")
  expect_equal(colnames(x), names(.park_outlines_col_classes))
  expect_type(x$venue_id, "integer")
  expect_type(x$bearing_deg, "double")
  expect_identical(class(x$surveyed_on), "Date")
  expect_equal(x$surveyed_on, as.Date(c("2013-12-08", "2018-08-12")))
  expect_true(is.na(x$left_pole_ft[1]))
})

test_that("load_mlb_park_outlines warns and returns the contract columns on failure", {
  skip_on_cran()
  local_mocked_bindings(csv_from_url = function(...) stop("HTTP status was '404 Not Found'"))
  expect_warning(x <- load_mlb_park_outlines(), "404")
  expect_equal(nrow(x), 0)
  expect_equal(colnames(x), names(.park_outlines_col_classes))
  expect_identical(class(x$surveyed_on), "Date")
})

test_that("load_mlb_park_outlines live: one whole wall for each venue and window", {
  skip_on_cran()
  skip_load_test()
  x <- load_mlb_park_outlines()
  expect_gt(nrow(x), 0)
  walls <- split(x$bearing_deg, paste(x$venue_id, x$valid_from))
  for (wall in walls) expect_equal(sort(wall), seq(-45, 45, by = 0.5))
  # x_ft and y_ft are the same points as bearing and distance
  expect_lt(max(abs(sqrt(x$x_ft^2 + x$y_ft^2) - x$distance_ft)), 0.2)
  # Fenway Park's posted lines are 310 and 302 feet
  fenway <- x[x$venue_id == 3L & x$valid_from <= 2025L & x$valid_to >= 2025L, ]
  lines <- fenway$distance_ft[match(c(-45, 45), fenway$bearing_deg)]
  expect_true(all(abs(lines - c(310, 302)) < 5))
})
