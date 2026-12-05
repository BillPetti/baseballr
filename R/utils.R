.datatable.aware <- TRUE

#' @title
#' **Read HTML from Baseball Reference with retry on rate-limit (429)**
#'
#' @description
#' Baseball Reference rate-limits (HTTP 429) scrapers that make rapid
#' sequential requests.  `xml2::read_html()` has no built-in retry, so a
#' 429 surfaces as a generic error and the caller's `tryCatch` swallows it
#' into a misleading "Invalid arguments or no data available" message (#344).
#'
#' This helper uses `httr2::req_retry()` to retry 429 / 503 responses
#' with exponential backoff (up to 3 tries), then passes the response
#' body to `xml2::read_html()`.  A 5-second courtesy delay mirrors the
#' existing NCAA scraper convention.
#'
#' @param url A Baseball Reference URL.
#' @param max_tries Integer. Maximum number of attempts (default 3).
#' @return An XML document as returned by [xml2::read_html()].
#' @keywords internal
bref_read_html <- function(url, max_tries = 3L) {
  resp <- httr2::request(url) |>
    httr2::req_headers(
      "User-Agent" = "Mozilla/5.0 (compatible; baseballr R package)"
    ) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(
      max_tries = max_tries,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429L, 503L)
    ) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()

  # Courtesy delay to avoid tripping Baseball Reference rate limits.
  Sys.sleep(5)

  if (httr2::resp_status(resp) != 200L) {
    stop(sprintf("HTTP %d fetching %s", httr2::resp_status(resp), url))
  }

  xml2::read_html(httr2::resp_body_string(resp))
}

#' @title
#' **Retry an http request (with optional proxy) and rate-limit**
#' @description
#' `httr2`-based GET helper used by the NCAA (`stats.ncaa.org`) scrapers. Pass a
#' `proxy` through `...` to route the request through a proxy, e.g.
#' \preformatted{
#' ncaa_roster(team_id = 104, year = 2023,
#'   proxy = list(url = "http://HOST:PORT", username = "USER", password = "PASS"))
#' }
#' The `stats.ncaa.org` edge (Akamai) rate-limits and IP-bans aggressive
#' scrapers, so this helper sleeps 5 seconds after every request. Rotate proxies
#' across calls to spread load.
#' @param url Request url
#' @param ... currently unused (kept for backwards compatibility)
#' @param headers A named character vector of request headers. Defaults to
#'   `.ncaa_headers()` (a modern browser header set that passes the
#'   `stats.ncaa.org` Akamai edge).
#' @param proxy Optional proxy. Either a URL string (e.g.
#'   `"http://user:pass@host:port"`) or a list of arguments for
#'   [httr2::req_proxy()] (e.g. `list(url = "http://host:port", username = "u",
#'   password = "p")`). Defaults to `getOption("baseballr.proxy")`, so a proxy
#'   can be set once per session with
#'   `options(baseballr.proxy = list(url = ..., username = ..., password = ...))`.
#' @keywords internal
#' @return An [httr2::response] object.
request_with_proxy <- function(url, ..., headers = .ncaa_headers(),
                               proxy = getOption("baseballr.proxy")){
  req <- httr2::request(url) |>
    httr2::req_headers(!!!headers) |>
    httr2::req_timeout(15) |>
    # Only 429 / 503 are worth retrying. A 403 is Akamai's "Access Denied" and
    # never clears on retry -- it's handled by the browser fallback below, so
    # retrying it just wastes the backoff budget.
    httr2::req_retry(
      max_tries = 3,
      is_transient = function(resp) httr2::resp_status(resp) %in% c(429L, 503L)
    ) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (!is.null(proxy)) {
    req <- if (is.list(proxy)) {
      do.call(httr2::req_proxy, c(list(req), proxy))
    } else {
      httr2::req_proxy(req, url = proxy)
    }
  }
  resp <- httr2::req_perform(req)
  # Mandatory courtesy delay: stats.ncaa.org aggressively rate-limits / IP-bans.
  Sys.sleep(5)
  # Akamai bot protection: stats.ncaa.org blocks httr2/curl regardless of
  # headers, either with a hard 403 or a *soft* HTTP-200 interstitial challenge
  # (a tiny `bm-verify` JS-redirect body). Detect both, fall back to a stealth
  # headless-Chrome fetch, and wrap the rendered HTML in a synthetic 200 response
  # so every caller (`resp_body_string()` -> `read_html()`) is unaffected. No-op
  # for other hosts, for genuinely-served pages, and when chromote is absent.
  if (grepl("stats\\.ncaa\\.org", url)) {
    body_peek <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    # A terms-and-conditions page a person must agree to (#442): baseballr does
    # not accept terms on anyone's behalf, so stop and name it.
    if (.ncaa_is_terms_wall(resp$url, body_peek)) .ncaa_abort_terms_wall(url)
    blocked <- httr2::resp_status(resp) == 403L || .ncaa_is_blocked(body_peek)
    if (blocked) {
      html <- .ncaa_chromote_fetch(url)
      if (.ncaa_is_terms_wall(NULL, html)) .ncaa_abort_terms_wall(url)
      if (!is.null(html) && nchar(html) > 0) {
        resp <- httr2::response(
          status_code = 200L,
          url = url,
          headers = list("Content-Type" = "text/html; charset=utf-8"),
          body = charToRaw(enc2utf8(html))
        )
      }
    }
  }
  resp
}

#' @title **Progressively**
#'
#' @description This function helps add progress-reporting to any function - given function `f()` and progressor `p()`, it will return a new function that calls `f()` and then (on-exiting) will call `p()` after every iteration.
#'
#' This is inspired by purrr's `safely`, `quietly`, and `possibly` function decorators.
#'
#' @param f a function to add progressr functionality to.
#' @param p a progressor function as created by `progressr::progressor()`
#' @keywords internal
#'
#' @return a function that does the same as `f` but it calls `p()` after iteration.
progressively <- function(f, p = NULL){
  if (!is.null(p) && !inherits(p, "progressor")) stop("`p` must be a progressor function!")
  if (is.null(p)) p <- function(...) NULL
  force(f)
  
  function(...){
    on.exit(p("loading..."))
    f(...)
  }
  
}

# Run a wrapper's tryCatch() body, re-raising each warning with the wrapper's name.
#
# A `warning =` handler on tryCatch() unwinds `expr` at the first warning, so a
# harmless parse warning made the wrapper return its empty default. Wrap the
# body instead -- `tryCatch(expr = .baseballr_with_warnings("<fn>", { ... }),
# error = ...)` -- and each warning is re-raised as a classed `baseballr_warning`
# naming `fn` while the body finishes. The original classes are kept, so a
# `suppressWarnings(classes = <original>)` filter still matches; a warning an
# inner wrapper already re-raised passes through unchanged. When `fn` is an
# internal helper (a name starting with `.`, such as the shared ESPN
# `.espn_baseball_*()` helpers), the warning names the exported function the
# user called instead.
.baseballr_with_warnings <- function(fn, expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (inherits(w, "baseballr_warning")) return() # already named by an inner wrapper
      fn <- .baseballr_user_fn(fn)
      msg <- conditionMessage(w)
      orig <- setdiff(class(w), c("simpleWarning", "rlang_warning", "warning", "condition"))
      cli::cli_warn(c("!" = "{fn}(): {msg}"), class = c("baseballr_warning", orig), call = NULL)
      invokeRestart("muffleWarning")
    }
  )
}

# The outermost exported baseballr function on the call stack, for a condition
# raised in an internal helper; `fn` itself when it is not internal, or when no
# export is on the stack (`"baseballr"` when `fn` is not given either). An
# export called without its name, as `lapply(ids, espn_mlb_player_seasons)`
# calls it (`FUN`), is found by identity.
.baseballr_user_fn <- function(fn = NULL) {
  if (!is.null(fn) && !startsWith(fn, ".")) return(fn)
  ns <- asNamespace("baseballr")
  exports <- getNamespaceExports("baseballr")
  calls <- sys.calls()
  for (i in seq_along(calls)) {
    f <- calls[[i]][[1]]
    if (is.call(f) && (identical(f[[1]], quote(`::`)) || identical(f[[1]], quote(`:::`)))) f <- f[[3]]
    if (is.name(f) && as.character(f) %in% exports) return(as.character(f))
    fun <- sys.function(i)
    if (is.function(fun) && identical(environment(fun), ns)) {
      for (nm in exports) if (identical(ns[[nm]], fun)) return(nm)
    }
  }
  fn %||% "baseballr"
}

#' @title
#' **Load .csv / .csv.gz file from a remote connection**
#' @description
#' This is a thin wrapper on data.table::fread
#' @param ... passed to data.table::fread
#' @keywords internal
#' @importFrom data.table fread
csv_from_url <- function(...){
  data.table::fread(...)
}

#' @title
#' **Load .rds file from a remote connection**
#' @param url a character url
#' @keywords internal
#' @return a dataframe as created by [`readRDS()`]
#' @importFrom data.table data.table setDT
#' @import rvest
rds_from_url <- function(url) {
  # Hold the read's warnings until the frame is checked: an .rds that holds
  # arrow vectors raises a "cannot unserialize ALTVEC" warning for each such
  # column without arrow, and the one warning below says what happened
  # instead, quoting them.
  warns <- list()
  load <- withCallingHandlers(
    .read_release_asset(url, .read_rds_url),
    warning = function(w) {
      warns[[length(warns) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  if (!inherits(load, "try-error") && !.rds_columns_complete(load)) {
    # An .rds written from arrow::read_parquet() can hold arrow ALTREP vectors.
    # Without the arrow package, readRDS() returns those columns zero-length
    # and the frame is unusable (#457).
    msg <- c(
      "Some columns of {.url {url}} came back shorter than its rows.",
      "!" = "The result is incomplete: it is missing this file."
    )
    why <- unique(vapply(warns, conditionMessage, character(1)))
    why <- why[seq_len(min(3L, length(why)))]
    # cli would read braces in a quoted warning as glue.
    why <- gsub("}", "}}", gsub("{", "{{", why, fixed = TRUE), fixed = TRUE)
    names(why) <- rep("x", length(why))
    msg <- c(msg, why)
    if (!is_installed("arrow")) {
      msg <- c(msg, "i" = paste(
        "The file may store them as arrow vectors, which need the {.pkg arrow}",
        "package: {.code install.packages(\"arrow\")}."
      ))
    }
    cli::cli_warn(msg, class = "baseballr_rds_incomplete")
    return(data.table::data.table())
  }
  for (w in warns) warning(w)
  if (inherits(load, "try-error")) return(data.table::data.table())

  data.table::setDT(load)
  return(load)
}

# TRUE unless `x` is a data frame with a column whose row count is not the
# frame's (NROW() counts the rows of a matrix or data frame column too).
.rds_columns_complete <- function(x) {
  !is.data.frame(x) || all(vapply(x, NROW, integer(1)) == nrow(x))
}

# Read one release asset with `read(url)`, retrying a failed read.
#
# A slow asset used to hit R's default 60 s `timeout`, and the loader dropped
# that season from a multi-season load with a vague warning. The timeout is
# raised to at least 150 s for the read (a larger user setting is kept), and a
# failed read is tried again after 1 s and 2 s. A 404 is not retried. Warnings
# from a read that then succeeds are passed on. When every try fails, it warns
# that the file is missing from the result and returns the `try-error`.
.read_release_asset <- function(url, read, tries = 3L) {
  old <- options(timeout = max(150, getOption("timeout", 60)))
  on.exit(options(old), add = TRUE)
  for (i in seq_len(tries)) {
    warns <- list()
    out <- withCallingHandlers(
      try(read(url), silent = TRUE),
      warning = function(w) {
        warns[[length(warns) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    if (!inherits(out, "try-error")) {
      for (w in warns) warning(w)
      return(out)
    }
    why <- unique(c(conditionMessage(attr(out, "condition")),
                    vapply(warns, conditionMessage, character(1))))
    if (i == tries || any(grepl("HTTP status was '404", why, fixed = TRUE))) break
    Sys.sleep(i)
  }
  why <- paste(why, collapse = "; ")
  cli::cli_warn(c(
    "Failed to read {.url {url}} after {i} attempt{?s}.",
    "!" = "The result is incomplete: it is missing this file.",
    "x" = "{why}"
  ))
  out
}

.read_rds_url <- function(url) {
  con <- url(url)
  on.exit(close(con))
  readRDS(con)
}


# check if a package is installed
is_installed <- function(pkg) requireNamespace(pkg, quietly = TRUE)
# custom mode function from https://stackoverflow.com/questions/2547402/is-there-a-built-in-function-for-finding-the-mode/8189441
custom_mode <- function(x, na.rm = TRUE) {
  if (na.rm) {
    x <- x[!is.na(x)]
  }
  ux <- unique(x)
  return(ux[which.max(tabulate(match(x, ux)))])
}
# The function `message_completed` to create the green "...completed" message
# only exists to hide the option `in_builder` in dots
message_completed <- function(x, in_builder = FALSE) {
  if (isFALSE(in_builder)) {
    str <- paste0(my_time(), " | ", x)
    cli::cli_alert_success("{{.field {str}}}")
  } else if (in_builder) {
    cli::cli_alert_success("{my_time()} | {x}")
  }
}

user_message <- function(x, type) {
  if (type == "done") {
    cli::cli_alert_success("{my_time()} | {x}")
  } else if (type == "todo") {
    cli::cli_ul("{my_time()} | {x}")
  } else if (type == "info") {
    cli::cli_alert_info("{my_time()} | {x}")
  } else if (type == "oops") {
    cli::cli_alert_danger("{my_time()} | {x}")
  }
}

my_time <- function() strftime(Sys.time(), format = "%H:%M:%S")

rule_header <- function(x) {
  rlang::inform(
    cli::rule(
      left = ifelse(is_installed("crayon"), crayon::bold(x), glue::glue("\033[1m{x}\033[22m")),
      right = paste0("baseballr version ", utils::packageVersion("baseballr")),
      width = getOption("width")
    )
  )
}

rule_footer <- function(x) {
  rlang::inform(
    cli::rule(
      left = ifelse(is_installed("crayon"), crayon::bold(x), glue::glue("\033[1m{x}\033[22m")),
      width = getOption("width")
    )
  )
}

#' @import rvest
check_status <- function(res) {
  .baseballr_stop_for_http_status(res)
}

#' Raise a classed error for a non-2xx response
#'
#' The shared request helpers turn off httr2's status errors
#' (`req_error(is_error = function(resp) FALSE)`), so a helper that parses the
#' body straight away reads a 401, 404 or 500 error body as data.
#' `mlb_api_call()`, `fg_api_call()` and `check_status()` call this between the
#' request and the parse: a 2xx response is returned unchanged; anything else
#' raises a `baseballr_http_error` (also `baseballr_error`) whose message names
#' the status, the host and path, and the `message` (or `error`) field of a
#' JSON error body, and which carries `status` and `url` (without its query)
#' fields. A wrapper's `error =` handler then reports it with its cause.
#' @param resp An httr2 response.
#' @param call The call to show in the error.
#' @return `resp`, invisibly, when its status is 2xx.
#' @keywords internal
#' @noRd
.baseballr_stop_for_http_status <- function(resp, call = rlang::caller_env()) {
  status <- httr2::resp_status(resp)
  if (status >= 200L && status < 300L) return(invisible(resp))
  detail <- tryCatch({
    body <- jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = TRUE)
    if (is.list(body)) body$message %||% body$error else NULL
  }, error = function(e) NULL)
  detail <- if (is.character(detail) && length(detail) == 1L && nzchar(detail)) detail else NULL
  desc <- httr2::resp_status_desc(resp)
  url <- sub("\\?.*$", "", resp$url) # the query is not part of the cause
  rlang::abort(
    paste0(
      "HTTP ", status, if (!is.na(desc)) paste0(" ", desc), " from ", url,
      if (!is.null(detail)) paste0(": ", detail)
    ),
    class = c("baseballr_http_error", "baseballr_error"),
    status = status, url = url, call = call
  )
}

#' @title **Detect a stats.ncaa.org Akamai interstitial challenge**
#' @description
#' Some `stats.ncaa.org` routes (e.g. `/teams/{id}/season_to_date_stats`) are
#' gated behind Akamai Bot Manager. When challenged, the server returns HTTP 200
#' but the body is a short interstitial shell (a `bm-verify` meta-refresh, an
#' `akamai_validation.html` iframe, or a `request_quota_reached.html` notice)
#' rather than the data page. A static request cannot solve the challenge, so we
#' detect the shell and degrade gracefully instead of silently scraping a page
#' that has no data tables.
#' @param body A character scalar: the response body (HTML) as text.
#' @keywords internal
#' @return `TRUE` when `body` looks like an Akamai interstitial, else `FALSE`.
.ncaa_is_interstitial <- function(body) {
  if (length(body) != 1 || is.na(body)) return(TRUE)
  grepl("bm-verify|akamai_validation|request_quota_reached", body, ignore.case = TRUE)
}

#' @title **Detect the stats.ncaa.org terms-and-conditions page**
#' @description
#' Since late 2026 `stats.ncaa.org` redirects data pages to `/stats_terms`, a
#' form a visitor must tick "I agree" on before statistics are served.
#' @param final_url The response url after redirects.
#' @param body A character scalar: the response body (HTML) as text.
#' @keywords internal
#' @return `TRUE` when the response is the terms page, else `FALSE`.
.ncaa_is_terms_wall <- function(final_url, body) {
  grepl("^https?://stats\\.ncaa\\.org/stats_terms", final_url %||% "") ||
    grepl('action="/stats_terms"', body %||% "", fixed = TRUE)
}

#' @title **Stop on the stats.ncaa.org terms-and-conditions page**
#' @param url The url that was requested.
#' @param call The calling environment, for the error message.
#' @keywords internal
#' @return Never returns; signals an error of class
#'   `baseballr_ncaa_terms_error` (and `baseballr_error`).
.ncaa_abort_terms_wall <- function(url, call = rlang::caller_env()) {
  cli::cli_abort(
    c(
      "stats.ncaa.org asked to accept its Terms and Conditions instead of serving {.url {url}}.",
      "i" = "The site now sends data pages to {.url https://stats.ncaa.org/stats_terms} until a visitor ticks \"I agree\". baseballr does not accept terms on your behalf, so this page cannot be read."
    ),
    class = c("baseballr_ncaa_terms_error", "baseballr_error"),
    url = url,
    call = call
  )
}

#' @title **Resolve a stats.ncaa.org season-team id**
#' @description
#' `stats.ncaa.org` migrated team statistics from the franchise-centric
#' `/team/{team_id}/stats?...` query form to a season-team resource at
#' `/teams/{season_team_id}/season_to_date_stats`. The `season_team_id` is
#' year-specific and is **not** the franchise `team_id`. This helper resolves it
#' by reading the still-working roster page
#' (`/team/{team_id}/roster/{season_id}`) and extracting the "Team Statistics"
#' link it points to.
#' @param team_id Franchise team id used by the NCAA site.
#' @param season_id Season id from [load_ncaa_baseball_season_ids()] (the `id`
#'   column), i.e. the value the roster URL expects.
#' @param ... Passed through to [request_with_proxy()] (e.g. `proxy`).
#' @keywords internal
#' @return A length-1 character season-team id. Never `NA`: when the id cannot
#'   be resolved it signals an error of class `baseballr_error` naming the
#'   cause (`baseballr_ncaa_terms_error` for the terms page,
#'   `baseballr_http_error` for an HTTP error, `baseballr_ncaa_error`
#'   otherwise), so callers never build a url from a missing id.
#' @import rvest
.ncaa_resolve_season_team_id <- function(team_id, season_id, ...) {
  ncaa_abort <- function(msg) {
    cli::cli_abort(msg, class = c("baseballr_ncaa_error", "baseballr_error"),
                   call = rlang::caller_env(2))
  }
  if (length(season_id) != 1L || is.na(season_id)) {
    ncaa_abort("No stats.ncaa.org season id for that year, so the season-team id for team {team_id} cannot be resolved.")
  }
  roster_url <- paste0("https://stats.ncaa.org/team/", team_id, "/roster/", season_id)
  resp <- request_with_proxy(url = roster_url, ...)
  if (httr2::resp_is_error(resp)) .baseballr_stop_for_http_status(resp)
  body <- httr2::resp_body_string(resp)
  if (.ncaa_is_interstitial(body)) {
    ncaa_abort("stats.ncaa.org served an Akamai bot-challenge page instead of {.url {roster_url}}, so the season-team id for team {team_id} cannot be resolved.")
  }

  hrefs <- body |>
    xml2::read_html() |>
    rvest::html_elements("a") |>
    rvest::html_attr("href")
  hit <- stringr::str_extract(hrefs, "teams/(\\d+)/season_to_date_stats", group = 1)
  hit <- hit[!is.na(hit)]
  if (length(hit) == 0) {
    ncaa_abort("{.url {roster_url}} has no Team Statistics link, so the season-team id for team {team_id} cannot be resolved.")
  }
  hit[[1]]
}

#' @importFrom magrittr %>%
#' @usage lhs \%>\% rhs
NULL

#' @import utils
utils::globalVariables(c("where"))


`%c%` <- function(x, y) {
  ifelse(!is.na(x), x, y)
}


#' @title
#' **Most Recent NCAA Baseball Season**
#' @return An integer indicating the year of the most recent season of NCAA baseball
#' @export
most_recent_ncaa_baseball_season <- function() {
  ifelse(
    as.double(substr(Sys.Date(), 6, 7)) >= 1,
    as.double(substr(Sys.Date(), 1, 4)),
    as.double(substr(Sys.Date(), 1, 4)) - 1
  )
}

#' @title
#' **Most Recent MLB Season**
#' @return An integer indicating the year of the most recent season of Major League Baseball
#' @export
most_recent_mlb_season <- function() {
  ifelse(
    as.double(substr(Sys.Date(), 6, 7)) >= 3,
    as.double(substr(Sys.Date(), 1, 4)),
    as.double(substr(Sys.Date(), 1, 4)) - 1
  )
}

#' @title
#' **Most Recent College Baseball Season**
#' @description NCAA college baseball seasons run roughly February through June
#'   (the College World Series finishes in late June) and are labelled by the
#'   year in which they end. This returns the current season's year from
#'   February onward, and the prior year in January (before the season opens).
#' @return An integer indicating the year of the most recent NCAA college
#'   baseball season.
#' @export
#' @examples
#' most_recent_college_baseball_season()
most_recent_college_baseball_season <- function() {
  ifelse(
    as.double(substr(Sys.Date(), 6, 7)) >= 2,
    as.double(substr(Sys.Date(), 1, 4)),
    as.double(substr(Sys.Date(), 1, 4)) - 1
  )
}
# Functions for custom class
# turn a data.frame into a tibble/baseballr_data
make_baseballr_data <- function(df, type, timestamp){
  out <- df |>
    tidyr::as_tibble()
  
  class(out) <- c("baseballr_data","tbl_df","tbl","data.frame")
  attr(out,"baseballr_timestamp") <- timestamp
  attr(out,"baseballr_type") <- type
  return(out)
}

#' @export
#' @return A print method for tibbles indicating the update timestamp of the resource
#' @noRd
print.baseballr_data <- function(x,...) {
  cli::cli_rule(left = "{attr(x,'baseballr_type')}",right = "{.emph baseballr {utils::packageVersion('baseballr')}}")
  
  if (!is.null(attr(x,'baseballr_timestamp'))) {
    cli::cli_alert_info(
      "Data updated: {.field {format(attr(x,'baseballr_timestamp'), tz = Sys.timezone(), usetz = TRUE)}}"
    )
  }
  
  NextMethod(print,x)
  invisible(x)
}

# rbindlist but maintain attributes of last file
rbindlist_with_attrs <- function(dflist){
  
  baseballr_timestamp <- attr(dflist[[length(dflist)]], "baseballr_timestamp")
  baseballr_type <- attr(dflist[[length(dflist)]], "baseballr_type")
  out <- data.table::rbindlist(dflist, use.names = TRUE, fill = TRUE)
  attr(out,"baseballr_timestamp") <- baseballr_timestamp
  attr(out,"baseballr_type") <- baseballr_type
  out
}

#' @importFrom magrittr %>%
#' @usage lhs \%>\% rhs
NULL

#' @import utils
utils::globalVariables(c("where"))



#' @keywords internal
"_PACKAGE"

