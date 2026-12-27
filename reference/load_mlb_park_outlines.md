# **Load the outfield wall outlines of MLB parks from the SportsDataverse data repo**

The shape of the outfield wall in fair territory at 21 MLB parks, one
row per half degree from the left-field line to the right-field line,
measured in the USGS 3DEP airborne lidar surveys (public domain).
Published as one season-less file to the `mlb_parks` release tag on the
[sportsdataverse-data
releases](https://github.com/sportsdataverse/sportsdataverse-data/releases)
by
[sdv-reference-data](https://github.com/sportsdataverse/sdv-reference-data).

An outline is one survey, and holds for the seasons around it in which
the park's posted distances did not change, `valid_from` to `valid_to`.
A park whose wall moved can have two (Camden Yards, Oracle Park); parks
and seasons with no usable survey are absent. To pick one, keep the rows
of a `venue_id` where the season is between the two.

Distances are good to about 3 feet. There are no wall heights and no
foul territory. `x_ft` and `y_ft` are feet from home plate with second
base straight up, ready to draw with
[`ggplot2::geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html).

## Usage

``` r
load_mlb_park_outlines(..., dbConnection = NULL, tablename = NULL)
```

## Arguments

- ...:

  Additional arguments passed to an underlying function that writes the
  data into a database.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `baseballr_data` tibble:

|  |  |  |
|----|----|----|
| col_name | types | description |
| league | character | League key (`mlb`). |
| venue_id | integer | MLB Stats API venue id; joins [`load_mlb_park_dimensions()`](https://billpetti.github.io/baseballr/reference/load_mlb_park_dimensions.md) and [`load_mlb_schedule()`](https://billpetti.github.io/baseballr/reference/load_mlb_schedule.md). |
| valid_from | integer | First season the outline holds for. |
| valid_to | integer | Last season the outline holds for. |
| bearing_deg | numeric | Degrees from the home plate to second base line: -45 left-field line, 45 right. |
| distance_ft | numeric | Level feet from home plate to the wall (at -45 and 45, the foul pole where seen). |
| x_ft | numeric | Feet right of the home plate to second base line (negative toward left field). |
| y_ft | numeric | Feet from home plate along the line to second base. |
| returns | integer | Laser returns on the wall within a degree; 0 where drawn across a gap. |
| survey | character | Name of the USGS lidar survey. |
| surveyed_on | Date | Day the survey was flown; `NA` if its files carry no date. |
| left_pole_ft | numeric | Feet from home plate to the left-field foul pole; `NA` where not seen. |
| right_pole_ft | numeric | Feet from home plate to the right-field foul pole; `NA` where not seen. |
| home_latitude | numeric | Latitude of home plate, decimal degrees, from the same survey. |
| home_longitude | numeric | Longitude of home plate, decimal degrees, from the same survey. |
| azimuth_deg | numeric | Degrees clockwise from north of the home plate to second base line. |

## Examples

``` r
# \donttest{
  try({
    walls <- load_mlb_park_outlines()
    # Fenway Park's wall in 2025
    fenway <- walls[walls$venue_id == 3 & walls$valid_from <= 2025 & walls$valid_to >= 2025, ]
    ggplot2::ggplot(fenway, ggplot2::aes(x_ft, y_ft)) +
      ggplot2::geom_path() +
      ggplot2::coord_fixed()
  })

# }
```
