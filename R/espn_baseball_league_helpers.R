# espn_baseball_league_helpers.R
# Internal helpers shared by the ESPN MLB league-wide catalog wrappers
# (`espn_mlb_*()`). Each helper takes `league = "mlb"`. None are exported.
# League validators (.espn_baseball_validate_league[_cat]) live in
# R/utils_espn.R (single source of truth, valid = "mlb").

# ---------------------------------------------------------------------------
# .espn_baseball_leaders
# ---------------------------------------------------------------------------

#' Internal: ESPN baseball league-wide statistical leaders
#'
#' Fetches `site.web.api.espn.com/apis/common/v3/sports/baseball/{league}/statistics/byathlete`
#' for the given season and season type and returns a flat tibble of leaders
#' (one row per category-athlete pair).
#'
#' @param league character. `"mlb"`.
#' @param season numeric. Season year.
#' @param season_type integer. 1 = preseason, 2 = regular (default), 3 = postseason.
#' @param ... Unused; reserved for forward compatibility.
#' @return A `baseballr_data` tibble, or `NULL` on error.
#' @noRd
.espn_baseball_leaders <- function(league, season, season_type = 2, ...) {
  .espn_baseball_validate_league_cat(league)
  .args <- list(league = league, season = season, season_type = season_type)

  result <- .empty_baseballr_data(paste0("ESPN ", toupper(league), " Leaders from ESPN.com"))

  # core-v2 leaders endpoint: categories[] -> leaders[], with the athlete and the
  # team as `$ref` links. (web-common-v3 statistics/byathlete answers 404 for MLB.)
  url <- paste0(
    "https://sports.core.api.espn.com/v2/sports/baseball/leagues/",
    league,
    "/seasons/", season,
    "/types/", season_type,
    "/leaders"
  )

  tryCatch(
    expr = .baseballr_with_warnings(".espn_baseball_leaders", {
      res <- .retry_request(url)
      check_status(res)
      raw <- jsonlite::fromJSON(.resp_text(res), simplifyVector = FALSE)
      text <- function(leaders, ...) {
        vapply(leaders, function(x) as.character(purrr::pluck(x, ..., .default = NA)), character(1))
      }

      rows <- dplyr::bind_rows(lapply(raw[["categories"]], function(category) {
        leaders <- category[["leaders"]]
        if (length(leaders) == 0L) return(NULL)
        data.frame(
          season        = as.integer(season),
          season_type   = as.integer(season_type),
          category      = as.character(category[["name"]] %||% NA_character_),
          abbreviation  = as.character(category[["abbreviation"]] %||% NA_character_),
          athlete_ref   = text(leaders, "athlete", "$ref"),
          team_ref      = text(leaders, "team", "$ref"),
          value         = vapply(leaders, function(x) as.numeric(x[["value"]] %||% NA_real_), numeric(1)),
          rank          = dplyr::coalesce(as.integer(text(leaders, "rank")), seq_along(leaders)),
          display_value = text(leaders, "displayValue"),
          stringsAsFactors = FALSE
        )
      }))

      if (nrow(rows) > 0L) {
        found <- .espn_fetch_refs(c(rows$athlete_ref, rows$team_ref), "athlete and team")
        rows <- data.frame(
          rows[c("season", "season_type", "category", "abbreviation")],
          athlete_id   = .espn_ref_id(rows$athlete_ref, "athletes"),
          athlete_name = .espn_ref_field(found, rows$athlete_ref, "displayName"),
          team_id      = .espn_ref_id(rows$team_ref, "teams"),
          team_abbrev  = .espn_ref_field(found, rows$team_ref, "abbreviation"),
          rows[c("value", "rank", "display_value")],
          stringsAsFactors = FALSE
        )
      }
      result <- rows |>
        dplyr::as_tibble() |>
        make_baseballr_data(paste0("ESPN ", toupper(league), " Leaders from ESPN.com"), Sys.time())
    }),
    error   = function(e) .report_api_error(
      e,
      hint = "Failed to retrieve ESPN {league} leaders for season={season}",
      args = .args
    ),
    finally = {}
  )
  return(result)
}

# The id in ESPN core `$ref` URLs: ".../venues/41?lang=en" with "venues" is "41".
.espn_ref_id <- function(ref, resource) {
  m <- regmatches(ref, regexec(paste0("/", resource, "/([0-9]+)"), ref))
  vapply(m, function(x) if (length(x) >= 2) x[[2]] else NA_character_, character(1))
}

# ESPN's core catalogs list their items as bare `$ref` links (they once listed
# the records themselves). The links as a character vector, NA where absent.
.espn_item_refs <- function(items) {
  as.character(items[["$ref"]] %||% rep(NA_character_, nrow(items)))
}

# ---------------------------------------------------------------------------
# .espn_baseball_venues
# ---------------------------------------------------------------------------

#' Internal: ESPN baseball venues catalog
#'
#' Reads the links in `sports.core.api.espn.com/v2/sports/baseball/leagues/{league}/venues`
#' and then each venue, ten at a time.
#'
#' @param league character. `"mlb"`.
#' @param ... Unused; reserved for forward compatibility.
#' @return A `baseballr_data` tibble, or `NULL` on error.
#' @noRd
.espn_baseball_venues <- function(league, ...) {
  .espn_baseball_validate_league_cat(league)
  .args <- list(league = league)

  result <- .empty_baseballr_data(paste0("ESPN ", toupper(league), " Venues from ESPN.com"))

  url <- paste0(
    "https://sports.core.api.espn.com/v2/sports/baseball/leagues/",
    league,
    "/venues"
  )

  tryCatch(
    expr = .baseballr_with_warnings(".espn_baseball_venues", {
      links <- .espn_core_links(url)
      found <- .espn_fetch_refs(links, "venue")
      field <- function(...) .espn_ref_field(found, links, ...)
      full_name <- field("fullName")

      result <- data.frame(
        venue_id      = .espn_ref_id(links, "venues"),
        # ESPN sends a short name for some venues only
        name          = dplyr::coalesce(field("shortName"), full_name),
        full_name     = full_name,
        address_city  = field("address", "city"),
        address_state = field("address", "state"),
        capacity      = as.integer(field("capacity")),
        indoor        = as.logical(field("indoor")),
        grass         = as.logical(field("grass")),
        images_url    = field("images", 1L, "href"),
        ref_url       = links,
        stringsAsFactors = FALSE
      ) |>
        dplyr::as_tibble() |>
        make_baseballr_data(paste0("ESPN ", toupper(league), " Venues from ESPN.com"), Sys.time())
    }),
    error   = function(e) .report_api_error(
      e,
      hint = "Failed to retrieve ESPN {league} venues",
      args = .args
    ),
    finally = {}
  )
  return(result)
}

# ---------------------------------------------------------------------------
# .espn_baseball_coaches
# ---------------------------------------------------------------------------

# The coaches of the catalog, each read from the record its `$ref` points at. A
# coach whose record fails keeps the id; one warning counts them and says why.
.espn_baseball_coach_rows <- function(ref_url) {
  coach_id <- .espn_ref_id(ref_url, "coaches")
  records <- lapply(ref_url, function(url) {
    tryCatch(
      {
        res <- .retry_request(url)
        check_status(res)
        jsonlite::fromJSON(.resp_text(res), simplifyVector = FALSE)
      },
      error = identity
    )
  })
  failed <- vapply(records, inherits, logical(1), what = "error")
  if (any(failed)) {
    causes <- unique(vapply(records[failed], conditionMessage, character(1)))
    cli::cli_warn(c(
      "ESPN's record failed for {sum(failed)} of {length(failed)} coaches: ids {coach_id[failed]}.",
      "x" = "{causes}"
    ))
    records[failed] <- list(list())
  }
  field <- function(...) {
    vapply(records, function(x) as.character(purrr::pluck(x, ..., .default = NA)), character(1))
  }
  first_name <- field("firstName")
  last_name <- field("lastName")
  full_name <- trimws(paste(dplyr::coalesce(first_name, ""), dplyr::coalesce(last_name, "")))
  data.frame(
    coach_id   = coach_id,
    first_name = first_name,
    last_name  = last_name,
    full_name  = dplyr::na_if(full_name, ""),
    experience = as.integer(field("experience")),
    team_id    = .espn_ref_id(field("team", "$ref"), "teams"),
    stringsAsFactors = FALSE
  )
}

#' Internal: ESPN baseball coaches catalog
#'
#' Fetches `sports.core.api.espn.com/v2/sports/baseball/leagues/{league}/seasons/{year}/coaches`
#' with standard core-v2 pagination, reads each coach's record, and returns a flat
#' tibble with one row per coach.
#'
#' @param league character. `"mlb"`.
#' @param season numeric. Season year.
#' @param ... Unused; reserved for forward compatibility.
#' @return A `baseballr_data` tibble, or `NULL` on error.
#' @noRd
.espn_baseball_coaches <- function(league, season, ...) {
  .espn_baseball_validate_league_cat(league)
  .args <- list(league = league, season = season)

  result <- .empty_baseballr_data(paste0("ESPN ", toupper(league), " Coaches from ESPN.com"))

  base_url <- paste0(
    "https://sports.core.api.espn.com/v2/sports/baseball/leagues/",
    league,
    "/seasons/",
    season,
    "/coaches?limit=100"
  )

  tryCatch(
    expr = .baseballr_with_warnings(".espn_baseball_coaches", {
      all_rows <- list()
      page_idx <- 1L
      page_cnt <- 1L
      max_pages <- 100L

      while (page_idx <= page_cnt && page_idx <= max_pages) {
        url <- paste0(base_url, "&page=", page_idx)
        res <- .retry_request(url)
        check_status(res)
        raw <- res %>% .resp_text() %>% jsonlite::fromJSON(simplifyDataFrame = TRUE)

        page_cnt <- as.integer(raw[["pageCount"]] %||% 1L)
        items    <- raw[["items"]]

        if (!is.null(items) && is.data.frame(items) && nrow(items) > 0) {
          all_rows[[page_idx]] <- .espn_baseball_coach_rows(.espn_item_refs(items))
        }

        page_idx <- page_idx + 1L
      }

      if (length(all_rows) == 0) {
        result <- data.frame(stringsAsFactors = FALSE) %>%
          dplyr::as_tibble() %>%
          make_baseballr_data(
            paste0("ESPN ", toupper(league), " Coaches from ESPN.com"),
            Sys.time()
          )
      } else {
        result <- dplyr::bind_rows(all_rows) %>%
          dplyr::as_tibble() %>%
          make_baseballr_data(
            paste0("ESPN ", toupper(league), " Coaches from ESPN.com"),
            Sys.time()
          )
      }
    }),
    error   = function(e) .report_api_error(
      e,
      hint = "Failed to retrieve ESPN {league} coaches for season={season}",
      args = .args
    ),
    finally = {}
  )
  return(result)
}

# ---------------------------------------------------------------------------
# .espn_baseball_athletes_index
# ---------------------------------------------------------------------------

#' Internal: ESPN baseball athletes index
#'
#' Fetches `sports.core.api.espn.com/v2/sports/baseball/leagues/{league}/seasons/{year}/athletes`
#' with pagination. Progress messages are emitted via `cli::cli_inform()` since
#' some leagues. rosters can exceed 10,000 entries across many pages.
#'
#' @param league character. `"mlb"`.
#' @param season numeric. Season year.
#' @param active logical. Return only active athletes when `TRUE`.
#' @param limit integer. Maximum number of rows to return.
#' @param ... Unused; reserved for forward compatibility.
#' @return A `baseballr_data` tibble, or `NULL` on error.
#' @noRd
.espn_baseball_athletes_index <- function(league, season, active = TRUE,
                                             limit = 25000L, ...) {
  .espn_baseball_validate_league_cat(league)
  .args <- list(
    league = league, season = season, active = active, limit = limit
  )

  result <- .empty_baseballr_data(paste0("ESPN ", toupper(league), " Athletes Index from ESPN.com"))

  # ESPN answers 400 to an `active` query for baseball, so `active` is accepted
  # and not used; each player's `status` says it.
  url <- paste0(
    "https://sports.core.api.espn.com/v2/sports/baseball/leagues/",
    league,
    "/seasons/",
    season,
    "/athletes"
  )

  tryCatch(
    expr = .baseballr_with_warnings(".espn_baseball_athletes_index", {
      links <- .espn_core_links(url, limit = limit)
      cli::cli_inform("Fetching {length(links)} athlete{?s} for {league} (season={season})...")
      found <- .espn_fetch_refs(links, "athlete")
      field <- function(...) .espn_ref_field(found, links, ...)

      result <- data.frame(
        athlete_id = .espn_ref_id(links, "athletes"),
        full_name  = field("fullName"),
        jersey     = field("jersey"),
        position   = field("position", "abbreviation"),
        team_id    = .espn_ref_id(field("team", "$ref"), "teams"),
        headshot   = field("headshot", "href"),
        status     = field("status", "type"),
        link       = links,
        ref_url    = links,
        stringsAsFactors = FALSE
      ) |>
        dplyr::as_tibble() |>
        make_baseballr_data(paste0("ESPN ", toupper(league), " Athletes Index from ESPN.com"), Sys.time())
    }),
    error   = function(e) .report_api_error(
      e,
      hint = "Failed to retrieve ESPN {league} athletes for season={season}",
      args = .args
    ),
    finally = {}
  )
  return(result)
}

# ---------------------------------------------------------------------------
# .espn_baseball_seasons
# ---------------------------------------------------------------------------

#' Internal: ESPN baseball seasons catalog
#'
#' Fetches `sports.core.api.espn.com/v2/sports/baseball/leagues/{league}/seasons?limit=200`
#' and returns a flat tibble of season rows.
#'
#' @param league character. `"mlb"`.
#' @param ... Unused; reserved for forward compatibility.
#' @return A `baseballr_data` tibble, or `NULL` on error.
#' @noRd
.espn_baseball_seasons <- function(league, ...) {
  .espn_baseball_validate_league_cat(league)
  .args <- list(league = league)

  result <- .empty_baseballr_data(paste0("ESPN ", toupper(league), " Seasons from ESPN.com"))

  url <- paste0(
    "https://sports.core.api.espn.com/v2/sports/baseball/leagues/",
    league,
    "/seasons"
  )

  tryCatch(
    expr = .baseballr_with_warnings(".espn_baseball_seasons", {
      links <- .espn_core_links(url)
      found <- .espn_fetch_refs(links, "season")
      field <- function(...) .espn_ref_field(found, links, ...)

      result <- data.frame(
        season            = as.integer(.espn_ref_id(links, "seasons")),
        start_date        = field("startDate"),
        end_date          = field("endDate"),
        display_name      = field("displayName"),
        season_type_count = as.integer(field("types", "count")),
        ref_url           = links,
        stringsAsFactors  = FALSE
      ) |>
        dplyr::as_tibble() |>
        make_baseballr_data(paste0("ESPN ", toupper(league), " Seasons from ESPN.com"), Sys.time())
    }),
    error   = function(e) .report_api_error(
      e,
      hint = "Failed to retrieve ESPN {league} seasons",
      args = .args
    ),
    finally = {}
  )
  return(result)
}

# ---------------------------------------------------------------------------
# .espn_baseball_season_info
# ---------------------------------------------------------------------------

#' Internal: ESPN baseball single-season info
#'
#' Fetches `sports.core.api.espn.com/v2/sports/baseball/leagues/{league}/seasons/{year}`
#' and returns a named list with components `Info`, `Types`, `Athletes`,
#' `Coaches`, `Teams`, and `Awards`. Components that contain only `$ref`
#' URLs are returned as character vectors -- they are NOT auto-resolved.
#'
#' @param league character. `"mlb"`.
#' @param season numeric. Season year.
#' @param ... Unused; reserved for forward compatibility.
#' @return Named list of tibbles/data frames, or an empty list on error.
#' @noRd
.espn_baseball_season_info <- function(league, season, ...) {
  .espn_baseball_validate_league_cat(league)
  .args <- list(league = league, season = season)

  result <- list()

  url <- paste0(
    "https://sports.core.api.espn.com/v2/sports/baseball/leagues/",
    league,
    "/seasons/",
    season
  )

  tryCatch(
    expr = .baseballr_with_warnings(".espn_baseball_season_info", {
      res <- .retry_request(url)
      check_status(res)
      raw <- res %>% .resp_text() %>% jsonlite::fromJSON(simplifyDataFrame = TRUE)

      # ---------- Info ----------
      info_keep <- c("year", "startDate", "endDate", "displayName", "type")
      info_vals <- raw[intersect(info_keep, names(raw))]
      # type may be nested
      if (!is.null(raw[["type"]])) {
        t <- raw[["type"]]
        if (is.list(t) && !is.data.frame(t)) {
          info_vals[["type_id"]]   <- as.character(t[["id"]] %||% NA_character_)
          info_vals[["type_name"]] <- as.character(t[["name"]] %||% NA_character_)
          info_vals[["type"]]      <- NULL
        }
      }
      result[["Info"]] <- data.frame(info_vals, stringsAsFactors = FALSE) %>%
        dplyr::as_tibble() %>%
        janitor::clean_names() %>%
        make_baseballr_data(
          paste0("ESPN ", toupper(league), " Season Info from ESPN.com"),
          Sys.time()
        )

      # Helper to build a ref-summary tibble for a list component
      .parse_ref_block <- function(block, label) {
        if (is.null(block)) {
          return(
            data.frame(stringsAsFactors = FALSE) %>%
              dplyr::as_tibble() %>%
              make_baseballr_data(
                paste0("ESPN ", toupper(league), " Season ", label, " from ESPN.com"),
                Sys.time()
              )
          )
        }
        cnt <- as.integer(block[["count"]] %||% NA_integer_)
        ref <- as.character(block[["$ref"]] %||% NA_character_)
        data.frame(
          count = cnt,
          ref   = ref,
          stringsAsFactors = FALSE
        ) %>%
          dplyr::as_tibble() %>%
          make_baseballr_data(
            paste0("ESPN ", toupper(league), " Season ", label, " from ESPN.com"),
            Sys.time()
          )
      }

      # ---------- Types ----------
      result[["Types"]] <- .parse_ref_block(raw[["types"]], "Types")

      # ---------- Athletes ----------
      result[["Athletes"]] <- .parse_ref_block(raw[["athletes"]], "Athletes")

      # ---------- Coaches ----------
      result[["Coaches"]] <- .parse_ref_block(raw[["coaches"]], "Coaches")

      # ---------- Teams ----------
      result[["Teams"]] <- .parse_ref_block(raw[["teams"]], "Teams")

      # ---------- Awards ----------
      result[["Awards"]] <- .parse_ref_block(raw[["awards"]], "Awards")
    }),
    error   = function(e) .report_api_error(
      e,
      hint = "Failed to retrieve ESPN {league} season info for season={season}",
      args = .args
    ),
    finally = {}
  )
  return(result)
}
