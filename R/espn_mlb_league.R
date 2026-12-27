# espn_mlb_league.R
# Public MLB shims for ESPN league-wide catalog endpoints.
# These are thin wrappers over the internal helpers in
# espn_baseball_league_helpers.R.

# ---------------------------------------------------------------------------
# espn_mlb_leaders
# ---------------------------------------------------------------------------

#' **Get ESPN MLB League Leaders**
#' @name espn_mlb_leaders
NULL
#' @title
#' **Get ESPN MLB League Leaders**
#' @rdname espn_mlb_leaders
#' @author Saiem Gilani
#' @param season Season year (numeric, e.g. 2025). Defaults to the most
#'   recent MLB season.
#' @param season_type Integer season type: 1 = preseason, 2 = regular
#'   (default), 3 = postseason.
#' @param ... Additional arguments; currently unused but retained for
#'   forward compatibility. Proxy configuration should use
#'   `options(baseballr.proxy = ...)` -- see `?baseballr` for details.
#' @return A single `baseballr_data` tibble with one row per category-athlete
#'   pair.
#'
#'    |col_name      |types     |description                                                                        |
#'    |:-------------|:---------|:----------------------------------------------------------------------------------|
#'    |season        |integer   |Season identifier (4-digit year or 'YYYY-YY' string).                              |
#'    |season_type   |integer   |Season type (1=pre-season, 2=regular season, 3=postseason, 4=off-season for ESPN). |
#'    |category      |character |Category label.                                                                    |
#'    |abbreviation  |character |Short abbreviation.                                                                |
#'    |athlete_id    |character |Unique athlete identifier (ESPN).                                                  |
#'    |athlete_name  |character |Name of the player.                                                                |
#'    |team_id       |character |Unique team identifier.                                                            |
#'    |team_abbrev   |character |Abbreviation of the team.                                                          |
#'    |value         |numeric   |Value of the statistic.                                                            |
#'    |rank          |integer   |Player's place in the category.                                                    |
#'    |display_value |character |Human-readable display value.                                                      |
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_leaders(season = 2024, season_type = 2)
#' }
espn_mlb_leaders <- function(season      = most_recent_mlb_season(),
                               season_type = 2,
                               ...) {
  .espn_baseball_leaders(
    league      = "mlb",
    season      = season,
    season_type = season_type,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_venues
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Venues**
#' @name espn_mlb_venues
NULL
#' @title
#' **Get ESPN MLB Venues**
#' @rdname espn_mlb_venues
#' @author Saiem Gilani
#' @param ... Additional arguments; currently unused but retained for
#'   forward compatibility. Proxy configuration should use
#'   `options(baseballr.proxy = ...)` -- see `?baseballr` for details.
#' @return A single `baseballr_data` tibble with one row per venue.
#'
#'    |col_name      |types     |description                                                                              |
#'    |:-------------|:---------|:----------------------------------------------------------------------------------------|
#'    |venue_id      |character |Unique venue identifier.                                                                 |
#'    |name          |character |Short name where ESPN has one, else the full name.                                       |
#'    |full_name     |character |Full venue name.                                                                         |
#'    |address_city  |character |City of the venue.                                                                       |
#'    |address_state |character |State of the venue.                                                                      |
#'    |capacity      |integer   |Seats in the venue; `NA`, because ESPN does not send it.                                  |
#'    |indoor        |logical   |Whether the venue is indoors.                                                            |
#'    |grass         |logical   |Whether the playing surface is grass.                                                    |
#'    |images_url    |character |Address of the first image of the venue.                                                 |
#'    |ref_url       |character |ESPN link to the venue.                                                                  |
#'
#'    ESPN lists venues as links only, so this makes one request per venue, ten
#'    at a time (174 for MLB, 965 for college baseball: about 2 and 7 seconds).
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_venues()
#' }
espn_mlb_venues <- function(...) {
  .espn_baseball_venues(
    league = "mlb",
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_coaches
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Coaches**
#' @name espn_mlb_coaches
NULL
#' @title
#' **Get ESPN MLB Coaches**
#' @rdname espn_mlb_coaches
#' @author Saiem Gilani
#' @param season Season year (numeric, e.g. 2025). Defaults to the most
#'   recent MLB season.
#' @param ... Additional arguments; currently unused but retained for
#'   forward compatibility. Proxy configuration should use
#'   `options(baseballr.proxy = ...)` -- see `?baseballr` for details.
#' @return A single `baseballr_data` tibble with one row per coach.
#'
#'    |col_name   |types     |description                                         |
#'    |:----------|:---------|:---------------------------------------------------|
#'    |coach_id   |character |Unique coach identifier (ESPN).                     |
#'    |first_name |character |Coach's first name.                                 |
#'    |last_name  |character |Coach's last name.                                  |
#'    |full_name  |character |Coach's full name.                                  |
#'    |experience |integer   |Years of experience.                                |
#'    |team_id    |character |ESPN team id (NA if ESPN gives the coach no team). |
#'
#'    ESPN lists coaches as links only, so this makes one request per coach
#'    (about 30).
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_coaches(season = 2025)
#' }
espn_mlb_coaches <- function(season = most_recent_mlb_season(),
                               ...) {
  .espn_baseball_coaches(
    league = "mlb",
    season = season,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_athletes_index
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athletes Index**
#' @name espn_mlb_athletes_index
NULL
#' @title
#' **Get ESPN MLB Athletes Index**
#' @rdname espn_mlb_athletes_index
#' @author Saiem Gilani
#' @param season Season year (numeric, e.g. 2025). Defaults to the most
#'   recent MLB season.
#' @param active logical. Not used: ESPN's baseball list has no such filter and
#'   holds every player it knows, retired ones included. Filter on `status`.
#' @param limit integer. Maximum number of rows to return, in ESPN's order.
#'   Default 5000, which takes about half a minute; ESPN lists some 37,700
#'   MLB players.
#' @param ... Additional arguments; currently unused but retained for
#'   forward compatibility. Proxy configuration should use
#'   `options(baseballr.proxy = ...)` -- see `?baseballr` for details.
#' @return A single `baseballr_data` tibble with one row per athlete.
#'
#'    |col_name   |types     |description                                   |
#'    |:----------|:---------|:---------------------------------------------|
#'    |athlete_id |character |Unique athlete identifier (ESPN).             |
#'    |full_name  |character |Player's full name.                           |
#'    |jersey     |character |Jersey number worn by the player.             |
#'    |position   |character |Player's position.                            |
#'    |team_id    |character |Unique team identifier.                       |
#'    |headshot   |character |Headshot image URL.                           |
#'    |status     |character |Status: active, inactive, retired, free-agent. |
#'    |link       |character |Address of the player's record in ESPN's API. |
#'    |ref_url    |character |The same address.                             |
#'
#'    ESPN lists players as links only, so this makes one request per player,
#'    ten at a time. The team is the player's last one in `season`; the jersey
#'    number and the status are ESPN's latest.
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_athletes_index(season = 2025, limit = 50)
#' }
espn_mlb_athletes_index <- function(season = most_recent_mlb_season(),
                                      active = TRUE,
                                      limit  = 5000L,
                                      ...) {
  .espn_baseball_athletes_index(
    league = "mlb",
    season = season,
    active = active,
    limit  = limit,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_seasons
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Seasons**
#' @name espn_mlb_seasons
NULL
#' @title
#' **Get ESPN MLB Seasons**
#' @rdname espn_mlb_seasons
#' @author Saiem Gilani
#' @param ... Additional arguments; currently unused but retained for
#'   forward compatibility. Proxy configuration should use
#'   `options(baseballr.proxy = ...)` -- see `?baseballr` for details.
#' @return A single `baseballr_data` tibble with one row per season.
#'
#'    |col_name          |types     |description                                                                                                            |
#'    |:-----------------|:---------|:----------------------------------------------------------------------------------------------------------------------|
#'    |season            |integer   |Season identifier (4-digit year or 'YYYY-YY' string).                                                                  |
#'    |start_date        |character |First day (ISO 8601, UTC).                                                                                                     |
#'    |end_date          |character |Last day (ISO 8601, UTC).                                                                                                      |
#'    |display_name      |character |Display name.                                                                                                          |
#'    |season_type_count |integer   |Number of parts the season has, such as preseason and regular season.                                                  |
#'    |ref_url           |character |ESPN link to the season.                                                                                               |
#'
#'    ESPN lists seasons as links only, so this makes one request per season, ten
#'    at a time (152 for MLB: about a second).
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_seasons()
#' }
espn_mlb_seasons <- function(...) {
  .espn_baseball_seasons(
    league = "mlb",
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_season_info
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Season Info**
#' @name espn_mlb_season_info
NULL
#' @title
#' **Get ESPN MLB Season Info**
#' @rdname espn_mlb_season_info
#' @author Saiem Gilani
#' @param season Season year (numeric, e.g. 2025). Defaults to the most
#'   recent MLB season.
#' @param ... Additional arguments; currently unused but retained for
#'   forward compatibility. Proxy configuration should use
#'   `options(baseballr.proxy = ...)` -- see `?baseballr` for details.
#' @return A named list of `baseballr_data` tibbles:
#'   `Info`, `Types`, `Athletes`, `Coaches`, `Teams`, `Awards`.
#'   `$ref` URL components are returned as character columns and are NOT
#'   auto-resolved -- use targeted endpoint functions for details.
#'
#'    **Info**
#'
#'    |col_name     |types     |description                                               |
#'    |:------------|:---------|:---------------------------------------------------------|
#'    |year         |integer   |4-digit year.                                             |
#'    |start_date   |character |Start date (YYYY-MM-DD).                                  |
#'    |end_date     |character |End date (YYYY-MM-DD).                                    |
#'    |display_name |character |Display name.                                             |
#'    |type_id      |character |Type identifier (numeric).                                |
#'    |type_name    |character |Name of the part of the season, such as 'Regular Season'. |
#'
#'    **Types / Athletes / Coaches / Teams / Awards**
#'
#'    |col_name |types     |description                                                      |
#'    |:--------|:---------|:----------------------------------------------------------------|
#'    |count    |integer   |Number of entries in the list; empty when ESPN does not send it. |
#'    |ref      |character |Address of the list in ESPN's API.                               |
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_season_info(season = 2025)
#' }
espn_mlb_season_info <- function(season = most_recent_mlb_season(),
                                   ...) {
  .espn_baseball_season_info(
    league = "mlb",
    season = season,
    ...
  )
}
