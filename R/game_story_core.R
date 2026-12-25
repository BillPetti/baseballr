# The game-story core behind mlb_game_story(): four normalized inputs onto the
# six frames (a port of sportsdataverse-py's sportsdataverse._common.game_story;
# the same core as hoopR's and wehoop's, with the play id an integer as in
# sportsdataverse-py, a period's own label taken from the plays, and pbp_partial
# in the summary).

.GS_PLAY_COLS <- c(
  "game_id", "play_id", "order", "period", "clock", "team_id", "text",
  "home_score", "away_score", "wpa"
)

.GS_SCHEMAS <- list(
  summary = c(
    game_id = "integer", home_team_id = "integer", away_team_id = "integer",
    home_score = "integer", away_score = "integer", winner_team_id = "integer",
    loser_team_id = "integer", margin = "integer", decided = "logical",
    periods_agree = "logical", n_periods = "integer", overtime = "logical",
    pbp_partial = "logical"
  ),
  edges = c(
    game_id = "integer", winner_team_id = "integer", loser_team_id = "integer",
    edge = "character", kind = "character", unit = "character", winner_value = "double",
    loser_value = "double", points_worth = "double", rank = "integer"
  ),
  moment = c(
    game_id = "integer", play_id = "integer", order = "integer", period = "integer",
    clock = "character", team_id = "integer", text = "character", wpa = "double",
    winner_wpa = "double", home_score = "integer", away_score = "integer", rule = "character"
  ),
  periods = c(
    game_id = "integer", period = "integer", period_label = "character",
    is_overtime = "logical", home_pts = "integer", away_pts = "integer",
    home_cum = "integer", away_cum = "integer"
  ),
  runs = c(
    game_id = "integer", team_id = "integer", points = "integer", start_order = "integer",
    end_order = "integer", start_period = "integer", end_period = "integer",
    home_score_after = "integer", away_score_after = "integer"
  ),
  performers = c(
    game_id = "integer", team_id = "integer", player_id = "integer",
    player_name = "character", metric = "character", value = "double"
  )
)

#' The six frames from the normalized inputs (rows with a `game_id`). An
#' optional `period_label` column in `plays` names a period in place of the
#' default label (the first non-NA one per game and period).
#' @keywords internal
#' @noRd
.gs_core <- function(games, edges, plays, players) {
  labels <- NULL
  if ("period_label" %in% names(plays)) {
    labels <- plays[!is.na(plays$game_id) & !is.na(plays$period) & !is.na(plays$period_label), , drop = FALSE]
    labels <- labels[!duplicated(paste(labels$game_id, labels$period)), c("game_id", "period", "period_label")]
  }
  # a game without both finals has no winner to explain
  games <- games[!is.na(games$home_score) & !is.na(games$away_score), , drop = FALSE]
  games <- games[!duplicated(games$game_id), , drop = FALSE]
  if (!nrow(games)) return(.gs_empty())
  home_won <- games$home_score >= games$away_score
  sides <- data.frame(
    games,
    decided = games$home_score != games$away_score,
    w = ifelse(home_won, games$home_team_id, games$away_team_id),
    l = ifelse(home_won, games$away_team_id, games$home_team_id),
    margin = abs(games$home_score - games$away_score)
  )
  sc <- .gs_scores(plays[plays$game_id %in% games$game_id, , drop = FALSE])
  periods <- .gs_periods(sides, sc, labels)
  gp <-.gs_gid(periods$game_id)
  ix <- match(sides$game_id, unique(periods$game_id))
  home_sum <- .gs_agg(periods$home_pts, gp, sum, NA_integer_)[ix]
  away_sum <- .gs_agg(periods$away_pts, gp, sum, NA_integer_)[ix]
  agree <- home_sum == sides$home_score & away_sum == sides$away_score
  any_ot <- function(v) any(v, na.rm = TRUE)
  overtime <- .gs_agg(periods$is_overtime, gp, any_ot, NA)[ix]
  in_games <- players$game_id %in% games$game_id
  summary <- data.frame(
    sides[, c("game_id", "home_team_id", "away_team_id", "home_score", "away_score")],
    winner_team_id = ifelse(sides$decided, sides$w, NA_integer_),
    loser_team_id = ifelse(sides$decided, sides$l, NA_integer_),
    margin = sides$margin,
    decided = sides$decided,
    periods_agree = agree %in% TRUE,
    n_periods = .gs_agg(periods$period, gp, max, NA_integer_)[ix],
    overtime = overtime %in% TRUE,
    # only sportsdataverse-py's college football adapter sets it; periods_agree
    # flags an MLB game whose plays miss the final
    pbp_partial = FALSE
  )
  list(
    summary = .gs_frame(summary[order(summary$game_id), , drop = FALSE], "summary"),
    edges = .gs_frame(.gs_core_edges(sides, edges), "edges"),
    moment = .gs_frame(.gs_moment(sides, sc), "moment"),
    periods = .gs_frame(periods, "periods"),
    runs = .gs_frame(.gs_runs(sides, sc), "runs"),
    performers = .gs_frame(.gs_performers(players[in_games, , drop = FALSE]), "performers")
  )
}

#' Plays in order, the running score carried forward (0-0 before the first),
#' with each side's change
#' @keywords internal
#' @noRd
.gs_scores <- function(plays) {
  sc <- plays[order(plays$game_id, plays$order, na.last = FALSE), , drop = FALSE]
  g <- sc$game_id
  for (col in c("home_score", "away_score")) {
    x <- .gs_ffill(sc[[col]], g)
    x[is.na(x)] <- 0L
    sc[[col]] <- x
  }
  sc$period <- .gs_ffill(sc$period, g)
  prev <- function(x) {
    y <- .gs_lag(x, g)
    y[is.na(y)] <- 0L
    y
  }
  sc$dh <- sc$home_score - prev(sc$home_score)
  sc$da <- sc$away_score - prev(sc$away_score)
  rownames(sc) <- NULL
  sc
}

#' Each period's points from the running score: its last score less the
#' previous period's; `labels` (game, period, label) overrides the default label
#' @keywords internal
#' @noRd
.gs_periods <- function(sides, sc, labels = NULL) {
  ok <- !is.na(sc$period)
  s <- sc[ok, , drop = FALSE]
  last <- !duplicated(paste(s$game_id, s$period), fromLast = TRUE)
  per <- data.frame(
    game_id = s$game_id[last], period = s$period[last],
    home_cum = s$home_score[last], away_cum = s$away_score[last]
  )
  per <- per[order(per$game_id, per$period), , drop = FALSE]
  g <- per$game_id
  reg <- sides$regulation_periods[match(g, sides$game_id)]
  lag0 <- function(x) {
    y <- .gs_lag(x, g)
    y[is.na(y)] <- 0L
    y
  }
  per$home_pts <- per$home_cum - lag0(per$home_cum)
  per$away_pts <- per$away_cum - lag0(per$away_cum)
  per$is_overtime <- per$period > reg
  per$period_label <- .gs_period_labels(per$period, reg)
  if (!is.null(labels)) {
    own <- labels$period_label[match(paste(per$game_id, per$period), paste(labels$game_id, labels$period))]
    per$period_label <- ifelse(is.na(own), per$period_label, own)
  }
  rownames(per) <- NULL
  per
}

#' `Q1`... within regulation (`H` for halves, `P` for hockey periods, bare
#' innings), then `OT`, `OT2`, ...
#' @keywords internal
#' @noRd
.gs_period_labels <- function(period, regulation) {
  prefix <- unname(c("2" = "H", "3" = "P", "4" = "Q", "9" = "")[as.character(regulation)])
  prefix[is.na(prefix)] <- ""
  ot <- period - regulation
  out <- ifelse(ot == 1L, "OT", paste0("OT", ot))
  out <- ifelse(period <= regulation, paste0(prefix, period), out)
  out[is.na(period) | is.na(regulation)] <- NA_character_
  out
}

#' The winner's edges, `points_worth` = the winner's points less the loser's,
#' ranked
#' @keywords internal
#' @noRd
.gs_core_edges <- function(sides, edges) {
  key <- function(g, t) ifelse(is.na(t), NA_character_, paste(g, t))
  ek <- key(edges$game_id, edges$team_id)
  w <- edges[!is.na(ek) & ek %in% key(sides$game_id, sides$w), , drop = FALSE]
  lo <- edges[!is.na(ek) & ek %in% key(sides$game_id, sides$l), , drop = FALSE]
  wk <- paste(w$game_id, w$edge, sep = "\r")
  lk <- paste(lo$game_id, lo$edge, sep = "\r")
  keys <- unique(c(wk, lk))
  wi <- match(keys, wk)
  li <- match(keys, lk)
  coal <- function(col) ifelse(is.na(wi), lo[[col]][li], w[[col]][wi])
  out <- data.frame(
    game_id = coal("game_id"), edge = coal("edge"), edge_order = coal("edge_order"),
    kind = coal("kind"), unit = coal("unit"),
    winner_value = w$value[wi], loser_value = lo$value[li],
    points_worth = w$points[wi] - lo$points[li],
    stringsAsFactors = FALSE
  )
  si <- match(out$game_id, sides$game_id)
  decided <- sides$decided[si]
  # on a tie there is no winner: the home side's view, with NA team ids so it is never read as one
  out$winner_team_id <- ifelse(decided, sides$w[si], NA_integer_)
  out$loser_team_id <- ifelse(decided, sides$l[si], NA_integer_)
  pw <- ifelse(is.na(out$points_worth), -Inf, out$points_worth)
  out <- out[order(out$game_id, -pw, out$edge_order), , drop = FALSE]
  out$rank <- .gs_seq(out$game_id)
  out
}

#' The play with the largest `|wpa|` (earliest on ties); with no `wpa`, the
#' winner's first score after the last play it was level or behind after
#' @keywords internal
#' @noRd
.gs_moment <- function(sides, sc) {
  v <- sc[!is.na(sc$wpa), , drop = FALSE]
  v <- v[order(v$game_id, -abs(v$wpa), v$order, na.last = FALSE), , drop = FALSE]
  wp <- v[!duplicated(v$game_id), , drop = FALSE]
  wp$rule <- rep("max_abs_wpa", nrow(wp))
  no_wp <- sides$game_id[sides$decided & !sides$game_id %in% wp$game_id]
  lead <- sc[sc$game_id %in% no_wp, , drop = FALSE]
  si <- match(lead$game_id, sides$game_id)
  w_home <- .gs_same(sides$w[si], sides$home_team_id[si])
  g <- lead$game_id
  m <- ifelse(w_home, lead$home_score - lead$away_score, lead$away_score - lead$home_score)
  i <- .gs_seq(g)
  # the last play the winner was level or behind after (0: 0-0 before the first play)
  # ponytail: a stale row that reads level or behind late in a game moves the moment to the winner's
  # next score; skipping rows whose running score goes back would keep it, at the cost of real corrections
  k <- if (length(g)) stats::ave(ifelse(m <= 0, i, 0L), g, FUN = max) else integer()
  # the winner's first own score after it: the winner leads on every play from there to the end,
  # and a correction to the other side's score is not a score; plays that end level or behind give none
  own <- ifelse(w_home, lead$dh, lead$da)
  hit <- lead[i > k & own > 0, , drop = FALSE]
  deciding <- hit[!duplicated(hit$game_id), , drop = FALSE]
  deciding$rule <- rep("deciding_score", nrow(deciding))
  cols <- c(.GS_PLAY_COLS, "rule")
  both <- rbind(wp[, cols, drop = FALSE], deciding[, cols, drop = FALSE])
  bi <- match(both$game_id, sides$game_id)
  both$winner_wpa <- ifelse(
    !sides$decided[bi], NA_real_,
    ifelse(.gs_same(sides$w[bi], sides$home_team_id[bi]), both$wpa, -both$wpa)
  )
  both[order(both$game_id), , drop = FALSE]
}

#' Each side's largest unanswered run (earliest on ties). A score correction
#' stays in the run in progress and counts against its side; both sides
#' scoring on one row answers any run.
#' @keywords internal
#' @noRd
.gs_runs <- function(sides, sc) {
  ch <- sc[sc$dh != 0L | sc$da != 0L, , drop = FALSE]
  if (!nrow(ch)) return(data.frame())
  dh <- ch$dh
  da <- ch$da
  s <- ifelse(
    dh > 0 & da <= 0, "home",
    ifelse(da > 0 & dh <= 0, "away", ifelse(dh > 0 | da > 0, "both", NA_character_))
  )
  g <- ch$game_id
  prev <- .gs_lag(.gs_ffill(s, g), g)
  new <- !is.na(s) & (is.na(prev) | s != prev)
  run <- stats::ave(as.integer(new), g, FUN = cumsum)
  side <- .gs_ffill(s, g)
  keep <- side %in% c("home", "away")
  ch <- ch[keep, , drop = FALSE]
  side <- side[keep]
  pts <- ifelse(side == "home", ch$dh, ch$da)
  k <- .gs_gid(paste(ch$game_id, run[keep]))
  first <- !duplicated(k)
  last <- .gs_last_idx(k)[first]
  runs <- data.frame(
    game_id = ch$game_id[first],
    side = side[first],
    points = .gs_agg(pts, k, sum, NA_integer_),
    start_order = ch$order[first],
    end_order = ch$order[last],
    start_period = ch$period[first],
    end_period = ch$period[last],
    home_score_after = ch$home_score[last],
    away_score_after = ch$away_score[last],
    stringsAsFactors = FALSE
  )
  o <- order(runs$game_id, runs$side, -runs$points, runs$start_order, na.last = FALSE)
  runs <- runs[o, , drop = FALSE]
  runs <- runs[!duplicated(paste(runs$game_id, runs$side)), , drop = FALSE]
  si <- match(runs$game_id, sides$game_id)
  runs$team_id <- ifelse(runs$side == "home", sides$home_team_id[si], sides$away_team_id[si])
  runs[order(runs$game_id, runs$side != "home"), , drop = FALSE]
}

#' Each side's top player by the metric, then the tiebreak, then the smaller id
#' @keywords internal
#' @noRd
.gs_performers <- function(players) {
  x <- players[!is.na(players$value) & !is.na(players$team_id), , drop = FALSE]
  tb <- ifelse(is.na(x$tiebreak), -Inf, x$tiebreak)
  x <- x[order(x$game_id, x$team_id, -x$value, -tb, x$player_id, na.last = FALSE), , drop = FALSE]
  x[!duplicated(paste(x$game_id, x$team_id)), , drop = FALSE]
}

# ---- small vector helpers (rows sorted by group; group ids never NA) ----

#' The frames without their rows that have no `game_id` (such a row belongs to
#' no game), with one warning counting them per frame
#' @keywords internal
#' @noRd
.gs_drop_na_ids <- function(frames) {
  n <- vapply(frames, function(f) if ("game_id" %in% names(f)) sum(is.na(f$game_id)) else 0L, integer(1))
  if (any(n > 0L)) {
    dropped <- paste(n[n > 0L], names(n)[n > 0L], collapse = ", ")
    cli::cli_warn("game_story: dropped rows without a {.field game_id} ({dropped})")
  }
  lapply(names(frames), function(k) {
    f <- frames[[k]]
    if (n[[k]] > 0L) f[!is.na(f$game_id), , drop = FALSE] else f
  }) |> stats::setNames(names(frames))
}

#' An id column as R integer (an `integer64` converts exactly or to NA)
#' @keywords internal
#' @noRd
.gs_int <- function(x) {
  if (inherits(x, "integer64")) {
    rlang::check_installed("bit64")
    return(bit64::as.integer.integer64(x))
  }
  as.integer(x)
}

#' Both non-NA and equal
#' @keywords internal
#' @noRd
.gs_same <- function(a, b) !is.na(a) & !is.na(b) & a == b

#' Group index in order of first appearance
#' @keywords internal
#' @noRd
.gs_gid <- function(k) match(k, unique(k))

#' One value per group (first-appearance order), `f` applied to the group's
#' elements; `empty` sets the type
#' @keywords internal
#' @noRd
.gs_agg <- function(x, gi, f, empty) {
  if (!length(gi)) return(empty[0])
  unname(vapply(split(x, gi), f, empty))
}

#' 1, 2, ... within each run of equal `g`
#' @keywords internal
#' @noRd
.gs_seq <- function(g) {
  if (!length(g)) return(integer())
  stats::ave(rep(1L, length(g)), g, FUN = cumsum)
}

#' For each element, the index of its group's last element
#' @keywords internal
#' @noRd
.gs_last_idx <- function(g) {
  if (!length(g)) return(integer())
  ends <- which(!duplicated(g, fromLast = TRUE))
  ends[match(g, g[ends])]
}

#' The previous element within the group (NA at each group's start)
#' @keywords internal
#' @noRd
.gs_lag <- function(x, g) {
  n <- length(x)
  if (!n) return(x)
  out <- x[c(NA_integer_, seq_len(n - 1L))]
  out[c(TRUE, g[-1L] != g[-n])] <- NA
  out
}

#' The last non-NA value carried forward within the group
#' @keywords internal
#' @noRd
.gs_ffill <- function(x, g) {
  n <- length(x)
  if (!n) return(x)
  i <- cummax(ifelse(is.na(x), 0L, seq_len(n)))
  i[i == 0L] <- NA_integer_
  i[!is.na(i) & g[i] != g] <- NA_integer_
  x[i]
}

#' Select a frame's schema columns in order, cast, as a tibble
#' @keywords internal
#' @noRd
.gs_frame <- function(df, name) {
  schema <- .GS_SCHEMAS[[name]]
  cast <- list(
    integer = as.integer, double = as.double,
    character = as.character, logical = as.logical
  )
  cols <- lapply(names(schema), function(col) cast[[schema[[col]]]](df[[col]]))
  names(cols) <- names(schema)
  tibble::as_tibble(cols)
}

#' The six frames with zero rows
#' @keywords internal
#' @noRd
.gs_empty <- function() {
  lapply(.GS_SCHEMAS, function(schema) {
    cols <- lapply(schema, function(type) vector(type, 0L))
    tibble::as_tibble(cols)
  })
}
