# ESPN sends a player's statistics as one vector of stat names and, for every
# game, split or season, a vector of values in the same order. These helpers
# turn that pair into one column per statistic.

# Statistics ESPN sends as text rather than as a number: a pitcher's decision
# ("W(1-0)") and his save, blown save or hold ("HLD(2)").
.espn_baseball_text_stats <- c("wins-losses", "saves-blownSaves-holds")

# One row per element of `stats` (or per row, when jsonlite read the vectors as
# a matrix). A value ESPN leaves out, or sends as "-", is NA.
.espn_baseball_stat_table <- function(stat_names, stats) {
  if (is.matrix(stats)) stats <- lapply(seq_len(nrow(stats)), function(i) stats[i, ])
  stat_names <- as.character(stat_names)
  if (length(stat_names) == 0L) return(dplyr::tibble(.rows = length(stats)))

  values <- lapply(seq_along(stat_names), function(i) {
    cell <- vapply(stats, function(row) as.character(row)[i], character(1))
    cell[cell %in% c("-", "")] <- NA_character_
    if (stat_names[i] %in% .espn_baseball_text_stats) return(cell)
    suppressWarnings(as.numeric(gsub(",", "", cell, fixed = TRUE)))
  })
  # clean_names() would split "RBIs" into "rb_is"
  names(values) <- janitor::make_clean_names(sub("^RBIs$", "rbi", stat_names))
  dplyr::as_tibble(values)
}

# One row per game from a game log's `events`, an object keyed by event id:
# the game's own fields, then the team's and the opponent's.
.espn_baseball_gamelog_games <- function(events) {
  scalars <- function(x) {
    x <- Filter(function(v) length(v) == 1L && !is.list(v), x)
    lapply(x, as.character)
  }
  rows <- lapply(seq_along(events), function(i) {
    event <- events[[i]]
    row <- scalars(event)
    for (side in c("team", "opponent")) {
      fields <- scalars(event[[side]])
      if (length(fields)) row <- c(row, stats::setNames(fields, paste0(side, "_", names(fields))))
    }
    row[["event_id"]] <- as.character(event[["id"]] %||% names(events)[i])
    dplyr::as_tibble(row)
  })
  dplyr::bind_rows(rows) |> janitor::clean_names()
}

# One row per game from a game log's `seasonTypes`: the part of the season
# ("2024 Regular Season", "2024 Postseason") and the player's statistics.
.espn_baseball_gamelog_stats <- function(season_types, stat_names) {
  none <- dplyr::tibble(event_id = character(0))
  if (!is.data.frame(season_types)) return(none)
  rows <- lapply(seq_len(nrow(season_types)), function(i) {
    # a category is a month of games, or a total with no `events`
    games <- Filter(is.data.frame, as.list(season_types[["categories"]][[i]][["events"]]))
    dplyr::bind_rows(lapply(games, function(game) {
      dplyr::bind_cols(
        dplyr::tibble(
          event_id         = as.character(game[["eventId"]]),
          season_type_name = as.character(season_types[["displayName"]][i])
        ),
        .espn_baseball_stat_table(stat_names, game[["stats"]] %||% vector("list", nrow(game)))
      )
    }))
  })
  rows <- dplyr::bind_rows(rows)
  if (nrow(rows) == 0L) return(none)
  dplyr::distinct(rows, .data$event_id, .keep_all = TRUE)
}

# ESPN's core API lists many things only as `$ref` links. Fetch each distinct
# link once and return the parsed answers, named by link. A link that fails is
# NULL, and the failures are reported once, with their causes.
.espn_fetch_refs <- function(refs, what) {
  refs <- unique(refs[!is.na(refs)])
  causes <- character(0)
  found <- lapply(refs, function(ref) {
    tryCatch(
      {
        res <- .retry_request(sub("^http://", "https://", ref))
        check_status(res)
        jsonlite::fromJSON(.resp_text(res), simplifyVector = FALSE)
      },
      error = function(e) {
        causes <<- c(causes, conditionMessage(e))
        NULL
      }
    )
  })
  if (length(causes) > 0L) {
    shown <- paste(utils::head(unique(causes), 3L), collapse = "; ")
    cli::cli_alert_warning("{Sys.time()}: {length(causes)} of {length(refs)} {what} lookups failed, so their details are NA: {shown}")
  }
  stats::setNames(found, refs)
}

# One text field from the answers of .espn_fetch_refs(), in the order of `refs`.
.espn_ref_field <- function(found, refs, field) {
  vapply(refs, function(ref) {
    as.character((if (is.na(ref)) NULL else found[[ref]][[field]]) %||% NA_character_)
  }, character(1), USE.NAMES = FALSE)
}

# jsonlite reads a one-element list of tables as a list: take the table out.
.espn_first_frame <- function(x) {
  if (is.list(x) && !is.data.frame(x) && length(x) == 1L) x[[1]] else x
}

# "Nate" and "Tomlinson " as "Nate Tomlinson"; NA when ESPN sends neither.
.espn_full_name <- function(first_name, last_name) {
  part <- function(x) trimws(dplyr::coalesce(as.character(x %||% NA_character_), ""))
  dplyr::na_if(trimws(paste(part(first_name), part(last_name))), "")
}
