# Loaders for the MLB park dimensions and wall outline tables published by
# sportsdataverse/sdv-reference-data to the sportsdataverse-data release tag
# mlb_parks. Schemas: that repo's CONTRACT.md ("mlb_park_dimensions" and
# "mlb_park_outlines"). Both read the csv through .groups_release_loader() (R/load_groups.R) with the contract's
# column classes, so venue_id is integer like the schedule loaders' ids.

.park_dimensions_col_classes <- c(
  league = "character", season = "integer", venue_id = "integer",
  venue_name = "character", retro_park_id = "character",
  left_line_ft = "integer", left_ft = "integer", left_center_ft = "integer",
  center_ft = "integer", right_center_ft = "integer", right_ft = "integer",
  right_line_ft = "integer", capacity = "integer", turf_type = "character",
  roof_type = "character", azimuth_deg = "numeric", elevation_ft = "integer",
  latitude = "numeric", longitude = "numeric", notes = "character"
)

#' @title
#' **Load MLB park dimensions by season from the SportsDataverse data repo**
#' @rdname load_mlb_park_dimensions
#' @description One row per MLB venue per season from 2001 on (regular-season,
#'   spring-training, neutral and international sites), with the fence
#'   distances, capacity, surface, roof, orientation and location **as of that
#'   season**, from the MLB Stats API `venues` endpoint. Published as one
#'   season-less file to the `mlb_parks` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases)
#'   by [sdv-reference-data](https://github.com/sportsdataverse/sdv-reference-data).
#'
#'   The API lags or misses some fence moves; cited corrections (such as Camden
#'   Yards, Kauffman Stadium, Petco Park, T-Mobile Park, Comerica Park and
#'   Citizens Bank Park) are applied and described in `notes`. So are lidar
#'   readings of which way Target Field and Truist Park face and of where Sutter
#'   Health Park is.
#' @inheritParams load_mlb_groups
#' @return A `baseballr_data` tibble:
#'
#'    |col_name        |types     |description                                                                       |
#'    |:---------------|:---------|:---------------------------------------------------------------------------------|
#'    |league          |character |League key (`mlb`).                                                               |
#'    |season          |integer   |Season (calendar year, 2001 on).                                                  |
#'    |venue_id        |integer   |MLB Stats API venue id (`venue.id` in MLB game feeds and schedules).              |
#'    |venue_name      |character |Venue name as of that season (e.g. PacBell Park 2001-03, Oracle Park 2019-).      |
#'    |retro_park_id   |character |Retrosheet park id (e.g. `BOS07`); `NA` for most spring-training parks.           |
#'    |left_line_ft    |integer   |Feet from home plate to the fence at the left-field pole.                         |
#'    |left_ft         |integer   |Feet to the fence at MLB's left-field marker.                                     |
#'    |left_center_ft  |integer   |Feet to the fence at MLB's left-centre marker.                                    |
#'    |center_ft       |integer   |Feet to the fence in straightaway centre field.                                   |
#'    |right_center_ft |integer   |Feet to the fence at MLB's right-centre marker.                                   |
#'    |right_ft        |integer   |Feet to the fence at MLB's right-field marker.                                    |
#'    |right_line_ft   |integer   |Feet from home plate to the fence at the right-field pole.                        |
#'    |capacity        |integer   |Seating capacity.                                                                 |
#'    |turf_type       |character |`Grass` or `Artificial Turf`.                                                     |
#'    |roof_type       |character |`Open`, `Retractable` or `Dome`.                                                  |
#'    |azimuth_deg     |numeric   |Degrees clockwise from north of the home plate to centre field line (Fenway 45).  |
#'    |elevation_ft    |integer   |Feet above sea level.                                                             |
#'    |latitude        |numeric   |Latitude, decimal degrees.                                                        |
#'    |longitude       |numeric   |Longitude, decimal degrees.                                                       |
#'    |notes           |character |`NA` unless a curated correction applies: what changed, why, and the citation.    |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_park_dimensions())
#' }
load_mlb_park_dimensions <- function(..., dbConnection = NULL, tablename = NULL) {
  old <- options(list(stringsAsFactors = FALSE, scipen = 999))
  on.exit(options(old), add = TRUE)
  .groups_release_loader("mlb", "park_dimensions",
    "MLB park dimensions from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename, ...,
    tag = "mlb_parks", cols = .park_dimensions_col_classes)
}

.park_outlines_col_classes <- c(
  league = "character", venue_id = "integer", valid_from = "integer",
  valid_to = "integer", bearing_deg = "numeric", distance_ft = "numeric",
  x_ft = "numeric", y_ft = "numeric", returns = "integer",
  survey = "character", surveyed_on = "Date", left_pole_ft = "numeric",
  right_pole_ft = "numeric", home_latitude = "numeric",
  home_longitude = "numeric", azimuth_deg = "numeric"
)

#' @title
#' **Load the outfield wall outlines of MLB parks from the SportsDataverse data repo**
#' @rdname load_mlb_park_outlines
#' @description The shape of the outfield wall in fair territory at 21 MLB
#'   parks, one row per half degree from the left-field line to the right-field
#'   line, measured in the USGS 3DEP airborne lidar surveys (public domain).
#'   Published as one season-less file to the `mlb_parks` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases)
#'   by [sdv-reference-data](https://github.com/sportsdataverse/sdv-reference-data).
#'
#'   An outline is one survey, and holds for the seasons around it in which the
#'   park's posted distances did not change, `valid_from` to `valid_to`. A park
#'   whose wall moved can have two (Camden Yards, Oracle Park); parks and seasons
#'   with no usable survey are absent. To pick one, keep the rows of a `venue_id`
#'   where the season is between the two.
#'
#'   Distances are good to about 3 feet. There are no wall heights and no foul
#'   territory. `x_ft` and `y_ft` are feet from home plate with second base
#'   straight up, ready to draw with [ggplot2::geom_path()].
#' @inheritParams load_mlb_groups
#' @return A `baseballr_data` tibble:
#'
#'    |col_name       |types     |description                                                                          |
#'    |:--------------|:---------|:------------------------------------------------------------------------------------|
#'    |league         |character |League key (`mlb`).                                                                  |
#'    |venue_id       |integer   |MLB Stats API venue id; joins [load_mlb_park_dimensions()] and [load_mlb_schedule()].|
#'    |valid_from     |integer   |First season the outline holds for.                                                  |
#'    |valid_to       |integer   |Last season the outline holds for.                                                   |
#'    |bearing_deg    |numeric   |Degrees from the home plate to second base line: -45 left-field line, 45 right.      |
#'    |distance_ft    |numeric   |Level feet from home plate to the wall (at -45 and 45, the foul pole where seen).    |
#'    |x_ft           |numeric   |Feet right of the home plate to second base line (negative toward left field).       |
#'    |y_ft           |numeric   |Feet from home plate along the line to second base.                                  |
#'    |returns        |integer   |Laser returns on the wall within a degree; 0 where drawn across a gap.               |
#'    |survey         |character |Name of the USGS lidar survey.                                                       |
#'    |surveyed_on    |Date      |Day the survey was flown; `NA` if its files carry no date.                           |
#'    |left_pole_ft   |numeric   |Feet from home plate to the left-field foul pole; `NA` where not seen.               |
#'    |right_pole_ft  |numeric   |Feet from home plate to the right-field foul pole; `NA` where not seen.              |
#'    |home_latitude  |numeric   |Latitude of home plate, decimal degrees, from the same survey.                       |
#'    |home_longitude |numeric   |Longitude of home plate, decimal degrees, from the same survey.                      |
#'    |azimuth_deg    |numeric   |Degrees clockwise from north of the home plate to second base line.                  |
#'
#' @export
#' @examples
#' \donttest{
#'   try({
#'     walls <- load_mlb_park_outlines()
#'     # Fenway Park's wall in 2025
#'     fenway <- walls[walls$venue_id == 3 & walls$valid_from <= 2025 & walls$valid_to >= 2025, ]
#'     ggplot2::ggplot(fenway, ggplot2::aes(x_ft, y_ft)) +
#'       ggplot2::geom_path() +
#'       ggplot2::coord_fixed()
#'   })
#' }
load_mlb_park_outlines <- function(..., dbConnection = NULL, tablename = NULL) {
  old <- options(list(stringsAsFactors = FALSE, scipen = 999))
  on.exit(options(old), add = TRUE)
  .groups_release_loader("mlb", "park_outlines",
    "MLB park wall outlines from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename, ...,
    tag = "mlb_parks", cols = .park_outlines_col_classes)
}
