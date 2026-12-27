# espn_mlb_athletes.R
# Public MLB shims for ESPN athlete endpoints.
# These are thin wrappers over the internal helpers in
# espn_baseball_athlete_helpers.R.

# ---------------------------------------------------------------------------
# espn_mlb_player_info
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Info**
#' @name espn_mlb_player_info
NULL
#' @title
#' **Get ESPN MLB Athlete Info**
#' @rdname espn_mlb_player_info
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Additional arguments; currently unused but retained for
#'   forward compatibility. Proxy configuration should use
#'   `options(baseballr.proxy = ...)` -- see `?baseballr` for details.
#' @return A named list of data frames: `Bio`, `Team`, `Position`,
#'   `Status`, `College`, `Draft`.
#'
#'    **Bio**
#'
#'    |col_name      |types     |description                       |
#'    |:-------------|:---------|:---------------------------------|
#'    |id            |character |Id.                               |
#'    |full_name     |character |Player's full name.               |
#'    |display_name  |character |Display name.                     |
#'    |jersey        |character |Jersey number worn by the player. |
#'    |age           |character |Player age (in years).            |
#'    |date_of_birth |character |Date of birth (YYYY-MM-DD).       |
#'    |headshot_href |character |Headshot image URL.               |
#'
#'    **Team**
#'
#'    |col_name     |types     |description         |
#'    |:------------|:---------|:-------------------|
#'    |id           |character |Id.                 |
#'    |abbreviation |character |Short abbreviation. |
#'    |display_name |character |Display name.       |
#'
#'    **Position**
#'
#'    |col_name     |types     |description         |
#'    |:------------|:---------|:-------------------|
#'    |id           |character |Id.                 |
#'    |name         |character |Display name.       |
#'    |abbreviation |character |Short abbreviation. |
#'
#'    **Status**
#'
#'    |col_name |types     |description             |
#'    |:--------|:---------|:-----------------------|
#'    |id       |character |Id.                     |
#'    |name     |character |Display name.           |
#'    |type     |character |Record type / category. |
#'
#'    **College**
#'
#'    |col_name |types     |description   |
#'    |:--------|:---------|:-------------|
#'    |id       |character |Id.           |
#'    |name     |character |Display name. |
#'    |mascot   |character |Team mascot.  |
#'
#'    **Draft**
#'
#'    |col_name  |types     |description                            |
#'    |:---------|:---------|:--------------------------------------|
#'    |year      |character |Year of the draft.                     |
#'    |round     |character |Round in which the player was drafted. |
#'    |selection |character |Pick at which the player was drafted.  |
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble select any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_info(athlete_id = "33192")
#' }
espn_mlb_player_info <- function(athlete_id, ...) {
  .espn_baseball_athlete_info(
    league     = "mlb",
    athlete_id = athlete_id,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_player_overview
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Overview**
#' @name espn_mlb_player_overview
NULL
#' @title
#' **Get ESPN MLB Athlete Overview**
#' @rdname espn_mlb_player_overview
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param season Season year (numeric). ESPN's overview shows the player as of
#'   today whichever season is asked for; [espn_mlb_player_gamelog()] has past
#'   seasons. Defaults to the most recent MLB season.
#' @param ... Additional arguments; currently unused.
#' @return A named list of data frames: `Statistics`, `NextGame`,
#'   `Last5Games`, `Headlines`, `FantasyOutlook`. A part ESPN sends nothing for
#'   (all of them, for many college players) is an empty data frame.
#'
#'    **Statistics**, one row per split (the season and the career)
#'
#'    |col_name   |types     |description                                              |
#'    |:----------|:---------|:--------------------------------------------------------|
#'    |split_name |character |Name of the split, such as 'Regular Season' or 'Career'. |
#'
#'    plus one numeric column per statistic ESPN lists for the player, such as
#'    `at_bats`, `hits`, `home_runs`, `rbi` and `ops` for a hitter, or `innings`,
#'    `strikeouts` and `era` for a pitcher. `innings` keeps baseball's notation:
#'    `6.2` is six innings and two outs.
#'
#'    **NextGame**, the last game played when the season is over
#'
#'    |col_name   |types     |description                                                     |
#'    |:----------|:---------|:---------------------------------------------------------------|
#'    |id         |character |ESPN event identifier of the game.                              |
#'    |date       |character |Start of the game (ISO 8601, UTC).                              |
#'    |name       |character |Name of the game, such as 'Tampa Bay Rays at New York Yankees'. |
#'    |short_name |character |Short name of the game, such as 'TB @ NYY'.                     |
#'
#'    **Last5Games**, newest first
#'
#'    |col_name              |types     |description                                           |
#'    |:---------------------|:---------|:-----------------------------------------------------|
#'    |id                    |character |ESPN event identifier of the game.                    |
#'    |at_vs                 |character |'vs' for a home game, '@' for a road game.            |
#'    |game_date             |character |Start of the game (ISO 8601, UTC).                    |
#'    |score                 |character |Final score, the winner's runs first.                 |
#'    |home_team_id          |character |ESPN identifier of the home team.                     |
#'    |away_team_id          |character |ESPN identifier of the away team.                     |
#'    |home_team_score       |character |Runs scored by the home team.                         |
#'    |away_team_score       |character |Runs scored by the away team.                         |
#'    |game_result           |character |Result for the player's team ('W' or 'L').            |
#'    |league_name           |character |Name of the league.                                   |
#'    |league_abbreviation   |character |Abbreviation of the league.                           |
#'    |league_short_name     |character |Short name of the league.                             |
#'    |team_id               |character |ESPN identifier of the player's team.                 |
#'    |team_uid              |character |ESPN universal identifier (UID) of the player's team. |
#'    |team_abbreviation     |character |Abbreviation of the player's team (e.g. 'NYY').       |
#'    |team_logo             |character |Logo URL of the player's team.                        |
#'    |team_is_all_star      |character |Whether the player's team is an All-Star team.        |
#'    |opponent_id           |character |ESPN identifier of the opponent.                      |
#'    |opponent_uid          |character |ESPN universal identifier (UID) of the opponent.      |
#'    |opponent_display_name |character |Name of the opponent.                                 |
#'    |opponent_abbreviation |character |Abbreviation of the opponent.                         |
#'    |opponent_logo         |character |Logo URL of the opponent.                             |
#'    |opponent_logo_dark    |character |Logo URL of the opponent, for dark backgrounds.       |
#'    |event_id              |character |ESPN event identifier of the game, the same as `id`.  |
#'
#'    plus the player's statistics in the game, one numeric column each.
#'
#'    **Headlines**
#'
#'    |col_name    |types     |description                                         |
#'    |:-----------|:---------|:---------------------------------------------------|
#'    |headline    |character |News headline.                                      |
#'    |description |character |Summary of the article.                             |
#'    |published   |character |Publication timestamp (ISO 8601).                   |
#'    |byline      |character |Author of the article.                              |
#'    |type        |character |Kind of article, such as 'HeadlineNews' or 'Media'. |
#'
#'    **FantasyOutlook**, the latest RotoWire note on the player
#'
#'    |col_name  |types     |description                                                                           |
#'    |:---------|:---------|:-------------------------------------------------------------------------------------|
#'    |outlook   |character |Text of the note.                                                                     |
#'    |headline  |character |The news the note is about.                                                           |
#'    |published |character |Time the note was published, as ESPN writes it (e.g. 'Wed Oct 21 08:25:32 PDT 2026'). |
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble select any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_overview(athlete_id = "33192", season = 2024)
#' }
espn_mlb_player_overview <- function(athlete_id,
                                       season = most_recent_mlb_season(),
                                       ...) {
  .espn_baseball_athlete_overview(
    league     = "mlb",
    athlete_id = athlete_id,
    season     = season,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_player_stats_v3
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Stats**
#' @name espn_mlb_player_stats_v3
NULL
#' @title
#' **Get ESPN MLB Athlete Stats**
#' @rdname espn_mlb_player_stats_v3
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param season Season year (numeric). Defaults to the most recent MLB season.
#' @param ... Additional arguments; currently unused.
#' @return A named list of tibbles, one per category ESPN sends, named as
#'   ESPN names it: `Career Batting`, `Postseason Batting`, `Expanded Batting`
#'   and `Advanced Batting` for a hitter, for example. Each has one row per
#'   season and team, for the player's whole career whichever `season` is asked
#'   for. `General`, `Offensive`, `Defensive`, `Rebounding`, `Shooting` and
#'   `Misc` are always in the list too, as empty tibbles: ESPN has no such
#'   categories for baseball.
#'
#'    |col_name  |types     |description                                                              |
#'    |:---------|:---------|:------------------------------------------------------------------------|
#'    |season    |integer   |Season (4-digit year).                                                   |
#'    |team_id   |character |ESPN identifier of the team.                                             |
#'    |team_slug |character |Name of the team as in ESPN's web addresses, such as 'new-york-yankees'. |
#'    |position  |character |Abbreviation of the player's position.                                   |
#'
#'    plus one numeric column per statistic of the category, such as
#'    `games_played` and `home_runs`.
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble select any_of bind_rows
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_stats_v3(athlete_id = "33192", season = 2024)
#' }
espn_mlb_player_stats_v3 <- function(athlete_id,
                                    season = most_recent_mlb_season(),
                                    ...) {
  .espn_baseball_athlete_stats(
    league     = "mlb",
    athlete_id = athlete_id,
    season     = season,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_player_gamelog
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Gamelog**
#' @name espn_mlb_player_gamelog
NULL
#' @title
#' **Get ESPN MLB Athlete Gamelog**
#' @rdname espn_mlb_player_gamelog
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param season Season year (numeric). Defaults to the most recent MLB season.
#' @param ... Additional arguments; currently unused.
#' @return A single tibble with one row per game, newest first.
#'
#'    |col_name              |types     |description                                           |
#'    |:---------------------|:---------|:-----------------------------------------------------|
#'    |id                    |character |ESPN event identifier of the game.                    |
#'    |at_vs                 |character |'vs' for a home game, '@' for a road game.            |
#'    |game_date             |character |Start of the game (ISO 8601, UTC).                    |
#'    |score                 |character |Final score, the winner's runs first.                 |
#'    |home_team_id          |character |ESPN identifier of the home team.                     |
#'    |away_team_id          |character |ESPN identifier of the away team.                     |
#'    |home_team_score       |character |Runs scored by the home team.                         |
#'    |away_team_score       |character |Runs scored by the away team.                         |
#'    |game_result           |character |Result for the player's team ('W' or 'L').            |
#'    |league_name           |character |Name of the league.                                   |
#'    |league_abbreviation   |character |Abbreviation of the league.                           |
#'    |league_short_name     |character |Short name of the league.                             |
#'    |event_note            |character |Note on the game, such as 'World Series - Game 5'.    |
#'    |team_id               |character |ESPN identifier of the player's team.                 |
#'    |team_uid              |character |ESPN universal identifier (UID) of the player's team. |
#'    |team_abbreviation     |character |Abbreviation of the player's team (e.g. 'NYY').       |
#'    |team_logo             |character |Logo URL of the player's team.                        |
#'    |team_is_all_star      |character |Whether the player's team is an All-Star team.        |
#'    |opponent_id           |character |ESPN identifier of the opponent.                      |
#'    |opponent_uid          |character |ESPN universal identifier (UID) of the opponent.      |
#'    |opponent_display_name |character |Name of the opponent.                                 |
#'    |opponent_abbreviation |character |Abbreviation of the opponent.                         |
#'    |opponent_logo         |character |Logo URL of the opponent.                             |
#'    |opponent_logo_dark    |character |Logo URL of the opponent, for dark backgrounds.       |
#'    |event_id              |character |ESPN event identifier of the game, the same as `id`.  |
#'    |week                  |character |Week of the season; empty for baseball.               |
#'    |season_type_name      |character |Part of the season, such as '2024 Regular Season'.    |
#'
#'    plus one numeric column per statistic ESPN lists for the player, such as
#'    `at_bats`, `hits`, `home_runs`, `rbi` and `ops` for a hitter, or `innings`,
#'    `strikeouts` and `era` for a pitcher. `innings` keeps baseball's notation:
#'    `6.2` is six innings and two outs.
#'    A pitcher's decisions are text: `wins_losses` ('W(1-0)') and
#'    `saves_blown_saves_holds` ('HLD(2)').
#'    Rates such as `avg` and `ops` are the player's season to date, not the
#'    game's.
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_gamelog(athlete_id = "33192", season = 2024)
#' }
espn_mlb_player_gamelog <- function(athlete_id,
                                      season = most_recent_mlb_season(),
                                      ...) {
  .espn_baseball_athlete_gamelog(
    league     = "mlb",
    athlete_id = athlete_id,
    season     = season,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_player_splits
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Splits**
#' @name espn_mlb_player_splits
NULL
#' @title
#' **Get ESPN MLB Athlete Splits**
#' @rdname espn_mlb_player_splits
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param season Season year (numeric). Defaults to the most recent MLB season.
#' @param ... Additional arguments; currently unused.
#' @return A single tibble with one row per split.
#'
#'    |col_name           |types     |description                                      |
#'    |:------------------|:---------|:------------------------------------------------|
#'    |category           |character |Kind of split, such as 'Overall' or 'Breakdown'. |
#'    |split_name         |character |Name of the split, such as 'vs. Left'.           |
#'    |split_abbreviation |character |Short name of the split.                         |
#'
#'    plus one numeric column per statistic ESPN lists for the player, such as
#'    `at_bats`, `hits`, `home_runs`, `rbi` and `ops` for a hitter, or `innings`,
#'    `strikeouts` and `era` for a pitcher. `innings` keeps baseball's notation:
#'    `6.2` is six innings and two outs.
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows select any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_splits(athlete_id = "33192", season = 2024)
#' }
espn_mlb_player_splits <- function(athlete_id,
                                     season = most_recent_mlb_season(),
                                     ...) {
  .espn_baseball_athlete_splits(
    league     = "mlb",
    athlete_id = athlete_id,
    season     = season,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_player_eventlog
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Eventlog**
#' @name espn_mlb_player_eventlog
NULL
#' @title
#' **Get ESPN MLB Athlete Eventlog**
#' @rdname espn_mlb_player_eventlog
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param season Season year (numeric). Defaults to the most recent MLB season.
#' @param ... Additional arguments; currently unused.
#' @return A single tibble with one row per game of the player's team. The
#'   links lead to ESPN's core-v2 API and are NOT followed.
#'
#'    |col_name        |types     |description                                  |
#'    |:---------------|:---------|:--------------------------------------------|
#'    |event_ref       |character |Link to the game.                            |
#'    |competition_ref |character |Link to the competition.                     |
#'    |team_ref        |character |Link to the team the player played for.      |
#'    |statistics_ref  |character |Link to the player's statistics in the game. |
#'    |team_id         |character |ESPN identifier of the team.                 |
#'    |played          |logical   |Whether the player played in the game.       |
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_eventlog(athlete_id = "33192", season = 2024)
#' }
espn_mlb_player_eventlog <- function(athlete_id,
                                       season = most_recent_mlb_season(),
                                       ...) {
  .espn_baseball_athlete_eventlog(
    league     = "mlb",
    athlete_id = athlete_id,
    season     = season,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_player_awards
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Awards**
#' @name espn_mlb_player_awards
NULL
#' @title
#' **Get ESPN MLB Athlete Awards**
#' @rdname espn_mlb_player_awards
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Additional arguments; currently unused.
#' @return A single tibble with one row per award and season, empty for a
#'   player without awards.
#'
#'    |col_name    |types     |description                                                 |
#'    |:-----------|:---------|:-----------------------------------------------------------|
#'    |season      |character |Season the award is for (4-digit year).                     |
#'    |award_id    |character |ESPN award identifier.                                      |
#'    |name        |character |Name of the award, such as 'Silver Slugger'.                |
#'    |description |character |Description of the award; empty when ESPN does not send it. |
#'    |date        |character |Always empty: ESPN does not date awards.                    |
#'    |type        |character |Always empty: ESPN does not sort awards by type.            |
#'    |ref_url     |character |Link to the award.                                          |
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble select any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_awards(athlete_id = "33192")
#' }
espn_mlb_player_awards <- function(athlete_id, ...) {
  .espn_baseball_athlete_awards(
    league     = "mlb",
    athlete_id = athlete_id,
    ...
  )
}

# ---------------------------------------------------------------------------
# espn_mlb_player_statisticslog
# ---------------------------------------------------------------------------

#' **Get ESPN MLB Athlete Statisticslog**
#' @name espn_mlb_player_statisticslog
NULL
#' @title
#' **Get ESPN MLB Athlete Statisticslog**
#' @rdname espn_mlb_player_statisticslog
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param season Season year (numeric). Defaults to the most recent MLB season.
#' @param ... Additional arguments; currently unused.
#' @return A single tibble for the player's whole career, whichever `season`
#'   is asked for: a total for each part of a season and one row per team the
#'   player had in it.
#'
#'    |col_name       |types     |description                                                             |
#'    |:--------------|:---------|:-----------------------------------------------------------------------|
#'    |season         |integer   |Season (4-digit year).                                                  |
#'    |season_type    |integer   |Part of the season (1 = preseason, 2 = regular season, 3 = postseason). |
#'    |type           |character |'total' for the whole part of the season, 'team' for one team.          |
#'    |team_id        |character |ESPN identifier of the team; empty on a total.                          |
#'    |statistics_ref |character |Link to the statistics.                                                 |
#'
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr as_tibble bind_rows any_of
#' @importFrom janitor clean_names
#' @export
#' @family ESPN MLB Functions
#' @examples
#' \donttest{
#'   espn_mlb_player_statisticslog(athlete_id = "33192", season = 2024)
#' }
espn_mlb_player_statisticslog <- function(athlete_id,
                                            season = most_recent_mlb_season(),
                                            ...) {
  .espn_baseball_athlete_statisticslog(
    league     = "mlb",
    athlete_id = athlete_id,
    season     = season,
    ...
  )
}
