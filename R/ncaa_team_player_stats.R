#' @rdname ncaa_team_player_stats
#' @title **Scrape NCAA baseball Team Player Stats (Division I, II, and III)**
#' @description This function allows the user to obtain batting, pitching, or fielding statistics for any school affiliated with the NCAA at the division I, II, or III levels. The function acquires data from the NCAA's website (stats.ncaa.org) and returns a tibble.
#' @param team_id The numerical ID that the NCAA website uses to identify a team
#' @param year The season for which data should be returned, in the form of "YYYY". Years currently available: 2013-2017.
#' @param type A string indicating whether to return "batting", "pitching", or "fielding" statistics
#' @param ... Additional arguments passed to an underlying function like httr.
#' @return A data frame with the following variables. The exact stat columns
#'   vary by `type` (batting / pitching / fielding); the table below shows the
#'   batting (`type = "batting"`) columns.
#'
#'    |col_name      |types     |description                                    |
#'    |:-------------|:---------|:----------------------------------------------|
#'    |year          |integer   |Season (4-digit year).                         |
#'    |team_name     |character |Team name.                                     |
#'    |team_id       |numeric   |Team NCAA id.                                  |
#'    |conference_id |integer   |Conference identifier.                         |
#'    |conference    |character |Conference name.                               |
#'    |division      |numeric   |NCAA division (1, 2, 3).                       |
#'    |player_id     |integer   |stats.ncaa.org player identifier.              |
#'    |player_url    |character |Full stats.ncaa.org url for the player page.   |
#'    |player_name   |character |Player name.                                   |
#'    |Yr            |character |Academic class/year (Fr, So, Jr, Sr).          |
#'    |Pos           |character |Primary fielding position.                     |
#'    |Jersey        |character |Jersey number (the site's "#" column).         |
#'    |GP            |numeric   |Games played.                                  |
#'    |GS            |numeric   |Games started.                                 |
#'    |BA            |numeric   |Batting average.                               |
#'    |OBPct         |numeric   |On-base percentage.                            |
#'    |SlgPct        |numeric   |Slugging percentage.                           |
#'    |R             |numeric   |Runs scored.                                   |
#'    |AB            |numeric   |At-bats.                                       |
#'    |H             |numeric   |Hits.                                          |
#'    |2B            |numeric   |Doubles.                                       |
#'    |3B            |numeric   |Triples.                                       |
#'    |TB            |numeric   |Total bases.                                   |
#'    |HR            |numeric   |Home runs.                                     |
#'    |RBI           |numeric   |Runs batted in.                                |
#'    |BB            |numeric   |Walks (bases on balls).                        |
#'    |HBP           |numeric   |Hit by pitch.                                  |
#'    |SF            |numeric   |Sacrifice flies.                               |
#'    |SH            |numeric   |Sacrifice hits (bunts).                        |
#'    |K             |numeric   |Strikeouts.                                    |
#'    |DP            |numeric   |Grounded into double plays (site's "OPP DP").  |
#'    |CS            |numeric   |Caught stealing.                               |
#'    |Picked        |numeric   |Times picked off.                              |
#'    |SB            |numeric   |Stolen bases.                                  |
#'    |RBI2out       |numeric   |Runs batted in with two outs.                  |
#'
#' @import dplyr
#' @import rvest
#' @importFrom stringr str_split
#' @details
#' Live usage (reads `stats.ncaa.org`, which is behind Akamai bot protection and
#' needs the optional `chromote` + Google Chrome browser fallback, so it is shown
#' here rather than as a runnable example):
#'
#' ```r
#' ncaa_team_player_stats(team_id = 234, year = 2023, type = "batting")
#' ```
#'
#' Since late 2026 `stats.ncaa.org` sends data pages to a Terms and Conditions
#' page (`/stats_terms`) that a visitor must agree to before statistics are
#' served. baseballr does not accept those terms on your behalf, so while the
#' site serves that page this function stops with an error of class
#' `baseballr_ncaa_terms_error`. It also stops with a `baseballr_error` when the
#' year's season id is unknown or the team's season-team id cannot be read from
#' its roster page, instead of requesting a url with a missing id.
#' @export

ncaa_team_player_stats <- function(team_id, year = most_recent_ncaa_baseball_season(), type = 'batting', ...) {
  
  if (is.null(team_id)) {
    cli::cli_abort("Enter valid team_id")
  }
  if (is.null(year)) {
    cli::cli_abort("Enter valid year as a number (YYYY)")
  }
  if (is.null(type) | !(type %in% c("batting","pitching", "fielding"))) {
    cli::cli_abort("Enter valid type: 'batting', 'pitching', 'fielding'")
  }
  
  if (year < 2013) {
    stop('you must provide a year that is greater than or equal to 2013')
  }

  df <- data.frame()

  tryCatch(
    expr = {
      # Team stats live at /team/{team_id}/stats, keyed by the season id and the
      # per-type stat-category id (batting_id / pitching_id) from the season-id
      # lookup. The previous batting branch passed `id` twice and never sent the
      # category id; both branches now use year_stat_category_id correctly.
      # NOTE: this endpoint is currently gated behind Akamai's bm-verify
      # interstitial, which a static request cannot solve (it works in a real
      # browser that runs the challenge JS). When challenged the function
      # degrades gracefully via .ncaa_is_interstitial() below.
      season_ids <- load_ncaa_baseball_season_ids() %>%
        dplyr::filter(.data$season == year)
      season_id <- season_ids %>% dplyr::pull("id")
      type_id <- season_ids %>%
        dplyr::pull(switch(type,
          pitching = "pitching_id",
          fielding = "fielding_id",
          "batting_id"
        ))

      # stats.ncaa.org migrated team stats from the franchise-centric
      # /team/{team_id}/stats form to a per-season resource at
      # /teams/{season_team_id}/season_to_date_stats. Resolve the season-team id
      # (read off the roster page) and request the category grid. The resolver
      # never returns NA: it errors with the cause, re-raised below.
      season_team_id <- .ncaa_resolve_season_team_id(team_id, season_id, ...)
      url <- paste0("https://stats.ncaa.org/teams/", season_team_id,
                    "/season_to_date_stats?year_stat_category_id=", type_id)

      team_stats_resp <- request_with_proxy(url = url, ...)
      payload_txt <- httr2::resp_body_string(team_stats_resp)

      if (httr2::resp_status(team_stats_resp) != 200 ||
          .ncaa_is_interstitial(payload_txt)) {
        cli::cli_alert_warning(
          paste0("{Sys.time()}: stats.ncaa.org returned an Akamai bot-challenge ",
                 "for the team {type} stats endpoint; no data could be retrieved. ",
                 "Install {{chromote}} + Google Chrome to enable the browser fallback.")
        )
        return(df)
      }

      data_read <- xml2::read_html(payload_txt)
      stat_grid <- data_read %>% rvest::html_element("#stat_grid")
      if (inherits(stat_grid, "xml_missing") || length(stat_grid) == 0) {
        cli::cli_alert_warning(
          "{Sys.time()}: No #stat_grid table found for team {team_id} ({year})."
        )
        return(df)
      }

      # One generic parse for batting / pitching / fielding. The redesigned grid
      # labels the jersey column "#" (callers expect "Jersey") and batting uses
      # "OPP DP" (callers expect "DP"). Identifier/text columns stay character;
      # every other column (the per-category stats) is coerced to numeric --
      # tolerant of the differing column sets across the three categories.
      df <- stat_grid %>%
        rvest::html_table() %>%
        as.data.frame(check.names = FALSE) %>%
        dplyr::rename(dplyr::any_of(c(Jersey = "#", DP = "OPP DP")))
      df$Player <- gsub("x ", "", df$Player)
      df$year <- year
      df$team_id <- team_id
      df <- df %>%
        dplyr::left_join(load_ncaa_baseball_teams(),
                         by = c("team_id" = "team_id", "year" = "year"))
      text_cols <- c("team_name", "conference", "Jersey", "Player", "Yr", "Pos",
                     "Ht", "B/T")
      stat_cols <- setdiff(names(df), text_cols)
      suppressWarnings(
        df <- df %>%
          dplyr::mutate(dplyr::across(dplyr::any_of(stat_cols),
                                      ~ as.numeric(as.character(.x))))
      )

      player_url <- data_read %>%
        html_elements('#stat_grid a') %>%
        html_attr('href') %>%
        as.data.frame() %>%
        dplyr::rename("player_url" = ".") %>%
        dplyr::mutate(player_url = paste0('https://stats.ncaa.org', .data$player_url))
      
      player_names_join <- data_read %>%
        html_elements('#stat_grid a') %>%
        html_text() %>%
        as.data.frame() %>%
        dplyr::rename("player_names_join" = ".")
      
      # The redesigned grid links to /players/{id}?... (was ...&stats_player_seq={id}).
      player_id <- player_url$player_url %>%
        stringr::str_extract("players/(\\d+)", group = 1) %>%
        as.data.frame() %>%
        dplyr::rename("player_id" = ".")
      
      player_url_comb <- dplyr::bind_cols(player_names_join, player_id, player_url)
      
      df <- df %>% 
        dplyr::left_join(player_url_comb, by = c('Player' = 'player_names_join'))
      df <- df %>% 
        dplyr::rename("player_name" = "Player")
      
      df <- df %>%
        dplyr::mutate_at(vars(player_url), as.character) %>%
        dplyr::mutate_at(c("conference_id", "player_id", "year"), as.integer) %>%
        dplyr::select(
          "year",
          "team_name",
          "team_id",
          "conference_id",
          "conference",
          "division",
          "player_id",
          "player_url",
          "player_name",
          "Yr",
          "Pos",
          "Jersey",
          tidyr::everything()) %>% 
      make_baseballr_data(glue::glue("NCAA Baseball Team {stringr::str_to_title(type)} Stats data from stats.ncaa.org"),Sys.time())
      
    },
    error = function(e) {
      # A named cause (terms page, HTTP error, unresolvable team id) is the
      # caller's to see, not a parse failure to swallow.
      if (inherits(e, "baseballr_error")) stop(e)
      cli::cli_alert_danger(
        paste0("{Sys.time()}: Could not retrieve or parse NCAA team {type} stats ",
               "for team {team_id} ({year}). The stats.ncaa.org page layout may ",
               "have changed or the request was challenged.")
      )
      cli::cli_alert_danger("Error: {conditionMessage(e)}")
    },
    finally = {
    }
  )
  return(df)
}


#' @rdname ncaa_scrape
#' @title **(legacy) Scrape NCAA baseball Team Player Stats (Division I, II, and III)**
#' @inheritParams ncaa_team_player_stats
#' @return A data frame with the following variables. The exact stat columns
#'   vary by `type` (batting / pitching / fielding); the table below shows the
#'   batting (`type = "batting"`) columns.
#'
#'    |col_name      |types     |description                                    |
#'    |:-------------|:---------|:----------------------------------------------|
#'    |year          |integer   |Season (4-digit year).                         |
#'    |team_name     |character |Team name.                                     |
#'    |team_id       |numeric   |Team NCAA id.                                  |
#'    |conference_id |integer   |Conference identifier.                         |
#'    |conference    |character |Conference name.                               |
#'    |division      |numeric   |NCAA division (1, 2, 3).                       |
#'    |player_id     |integer   |stats.ncaa.org player identifier.              |
#'    |player_url    |character |Full stats.ncaa.org url for the player page.   |
#'    |player_name   |character |Player name.                                   |
#'    |Yr            |character |Academic class/year (Fr, So, Jr, Sr).          |
#'    |Pos           |character |Primary fielding position.                     |
#'    |Jersey        |character |Jersey number (the site's "#" column).         |
#'    |GP            |numeric   |Games played.                                  |
#'    |GS            |numeric   |Games started.                                 |
#'    |BA            |numeric   |Batting average.                               |
#'    |OBPct         |numeric   |On-base percentage.                            |
#'    |SlgPct        |numeric   |Slugging percentage.                           |
#'    |R             |numeric   |Runs scored.                                   |
#'    |AB            |numeric   |At-bats.                                       |
#'    |H             |numeric   |Hits.                                          |
#'    |2B            |numeric   |Doubles.                                       |
#'    |3B            |numeric   |Triples.                                       |
#'    |TB            |numeric   |Total bases.                                   |
#'    |HR            |numeric   |Home runs.                                     |
#'    |RBI           |numeric   |Runs batted in.                                |
#'    |BB            |numeric   |Walks (bases on balls).                        |
#'    |HBP           |numeric   |Hit by pitch.                                  |
#'    |SF            |numeric   |Sacrifice flies.                               |
#'    |SH            |numeric   |Sacrifice hits (bunts).                        |
#'    |K             |numeric   |Strikeouts.                                    |
#'    |DP            |numeric   |Grounded into double plays (site's "OPP DP").  |
#'    |CS            |numeric   |Caught stealing.                               |
#'    |Picked        |numeric   |Times picked off.                              |
#'    |SB            |numeric   |Stolen bases.                                  |
#'    |RBI2out       |numeric   |Runs batted in with two outs.                  |
#'
#' @keywords legacy
#' @export
ncaa_scrape <- ncaa_team_player_stats