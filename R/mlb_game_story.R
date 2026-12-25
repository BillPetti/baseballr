#' **How the winner won it: an MLB game story in runs**
#'
#' @description
#' Turns the released plate appearances of one or many MLB games into six tidy
#' frames that explain the result: the winner's edges in runs, the plate
#' appearance that swung the game, the score by inning, each side's largest
#' unanswered run and each side's top player by win probability added. It
#' returns the same frames, column for column, as sportsdataverse-py's
#' `mlb_game_story()`, and a parity test replays that function's output on
#' real games.
#'
#' A plate appearance's **RE24** is the run expectancy of the base-out state
#' after it, less the state before it, plus the runs it scored (the state after
#' the half-inning's last plate appearance is worth 0). The state before each
#' plate appearance is the previous one's bases and outs within the
#' half-inning (empty, 0 outs at its start). An extra half-inning's automatic
#' runner starts on 2nd where the plate appearances show him: after the half's
#' first plate appearance a base is held by someone other than the batter, or
#' (past the 9th) that plate appearance scored more runs than a home run's
#' one, or made more outs than the batter's own.
#'
#' **Accounting** edges are `starting_pitching` and `bullpen`: the RE24 each
#' staff allowed, negated (runs saved against expectation); a side's starter is
#' the first pitcher it used. Together they are the winner's batting RE24 less
#' the loser's: the margin, less the run expectancy of an empty-base, no-out
#' start for each half-inning the winner batted beyond the loser (a home win
#' that skips the bottom of the 9th), so close to the margin, not equal to it.
#'
#' **Split** edges are `home_runs` (value and points: the runs scored on home
#' runs) and `risp_hits` (value: hits with a runner on 2nd or 3rd; points: the
#' runs scored on those plate appearances).
#'
#' The moment is the plate appearance with the largest absolute WPA (earliest
#' on ties); with no WPA, the winner's first score after the last plate
#' appearance it was level or behind after. `mlb_wpa` files published before
#' the win probability added fix of December 2026 key a plate appearance's WPA
#' to the next one's `at_bat_index`, with the last one's on a closing row past
#' the game's end: such a game is recognized by that row and its values are
#' moved back to the plate appearances that made them. The top performer is the
#' player with the most WPA as batter (his side's view) and as pitcher (the
#' other side's WPA, negated); ties go to the player with more plate
#' appearances. The releases carry ids, not names, so `player_name` is `NA`.
#'
#' The periods are innings rebuilt from the running score, so `periods_agree`
#' is `FALSE` when the plate appearances end on another score than the
#' schedule's final. Extra innings keep their number (`"10"`) and are
#' overtime.
#'
#' @param pbp The plate appearances of one or many games, one row per plate
#'   appearance, from the `mlb_pbp` sportsdataverse-data release
#'   (`https://github.com/sportsdataverse/sportsdataverse-data/releases/download/mlb_pbp/mlb_pbp_<season>.rds`,
#'   or `.parquet`). Needs `game_pk`, `at_bat_index`, `inning`,
#'   `half_inning`, `outs` (after the plate appearance), `home_score`,
#'   `away_score` (after it), `post_on_first_id`, `post_on_second_id`,
#'   `post_on_third_id`, `batter_id`, `pitcher_id`, `event` and
#'   `description`. A plate appearance listed twice under the same `game_pk`
#'   and `at_bat_index` counts once. Pass complete games: `wpa` is lined up by
#'   each game's last plate appearance.
#' @param schedule The games' schedule rows, from the `mlb_schedules` release
#'   (`.../releases/download/mlb_schedules/mlb_schedule_<season>.rds`). Needs
#'   `game_pk`, `season`, `home_team_id`, `away_team_id`, `home_score` and
#'   `away_score` (the final). Keep the finished games (`detailed_state`
#'   `"Final"`); a game without both finals is dropped.
#' @param wpa The games' win probability added, as returned by
#'   [load_mlb_wpa()]. Needs `game_id`, `at_bat_index` and `wpa` (the home win
#'   probability change).
#' @param re24 The run expectancy by base-out state for the games' seasons, as
#'   returned by [load_mlb_re24_matrix()]. Needs `season`, `base_state`,
#'   `outs` and `re`.
#'
#' @return A named list of six tibbles, each sorted by `game_id`. Only games in
#'   both `pbp` and `schedule` are kept. Rows without a game key (`game_pk` in
#'   `pbp` and `schedule`, `game_id` in `wpa`) are dropped with a warning. It
#'   aborts when `re24` has no run expectancy for one of the games' seasons,
#'   or for a plate appearance's base-out state.
#'
#'   `summary`: one row per game.
#'
#'    |col_name       |type      |description |
#'    |:--------------|:---------|:-----------|
#'    |game_id        |integer   |The game's MLB Stats API `game_pk`. |
#'    |home_team_id   |integer   |Home team's MLB team id. |
#'    |away_team_id   |integer   |Away team's MLB team id. |
#'    |home_score     |integer   |Home team's final runs from the schedule. |
#'    |away_score     |integer   |Away team's final runs from the schedule. |
#'    |winner_team_id |integer   |Winning team's id; `NA` on a tie. |
#'    |loser_team_id  |integer   |Losing team's id; `NA` on a tie. |
#'    |margin         |integer   |Winner's final runs less the loser's. |
#'    |decided        |logical   |`TRUE` when the game has a winner. |
#'    |periods_agree  |logical   |`TRUE` when the inning sums (from the running score) equal the schedule's final; `FALSE` flags plate appearances that end on another score. |
#'    |n_periods      |integer   |Innings played, extra innings included. |
#'    |overtime       |logical   |`TRUE` when the game went past the 9th. |
#'    |pbp_partial    |logical   |Always `FALSE` for MLB; kept so the frame matches sportsdataverse-py's, where it marks games told on plays that stop short of the final. It does not mean the plate appearances are complete: `periods_agree` is `FALSE` when they end on another score, but a game missing only scoreless ones still reads `TRUE` there. |
#'
#'   `edges`: one row per game and edge, ranked.
#'
#'    |col_name       |type      |description |
#'    |:--------------|:---------|:-----------|
#'    |game_id        |integer   |The game's `game_pk`. |
#'    |winner_team_id |integer   |Winning team's id (`NA` on a tie). |
#'    |loser_team_id  |integer   |Losing team's id (`NA` on a tie). |
#'    |edge           |character |Edge name. Accounting: `starting_pitching`, `bullpen`. Splits: `home_runs`, `risp_hits`. |
#'    |kind           |character |`accounting` for the two staffs' runs saved, which come to close to the margin; `split` for the overlapping run cuts. |
#'    |unit           |character |Always `runs`. |
#'    |winner_value   |double    |Winner's value: runs saved for a staff, runs on home runs, hits with a runner in scoring position. |
#'    |loser_value    |double    |Loser's value. |
#'    |points_worth   |double    |The winner's runs from the edge less the loser's; positive favours the winner. |
#'    |rank           |integer   |Rank of the edge within the game by `points_worth`, 1 = largest; equal worths keep the edge list's order. |
#'
#'   `moment`: the plate appearance that swung each game.
#'
#'    |col_name   |type      |description |
#'    |:----------|:---------|:-----------|
#'    |game_id    |integer   |The game's `game_pk`. |
#'    |play_id    |integer   |The plate appearance's `at_bat_index`. |
#'    |order      |integer   |The same `at_bat_index` (the game's plate-appearance order, from 0). |
#'    |period     |integer   |Inning of the plate appearance. |
#'    |clock      |character |Half of the inning: `top` or `bottom`. |
#'    |team_id    |integer   |Batting team. |
#'    |text       |character |The plate appearance's `description` (else its `event`). |
#'    |wpa        |double    |Home win probability after the plate appearance less before it (`NA` for a deciding score). |
#'    |winner_wpa |double    |The same change from the winner's side (`NA` on a tie). |
#'    |home_score |integer   |Home runs after the plate appearance. |
#'    |away_score |integer   |Away runs after the plate appearance. |
#'    |rule       |character |`max_abs_wpa`: the largest absolute WPA (earliest on ties); `deciding_score` where no plate appearance has one: the winner's first score after it was last level or behind, so it leads from there to the end. |
#'
#'   `periods`: one row per game and inning.
#'
#'    |col_name     |type      |description |
#'    |:------------|:---------|:-----------|
#'    |game_id      |integer   |The game's `game_pk`. |
#'    |period       |integer   |Inning, from 1. |
#'    |period_label |character |The inning's number (`"1"`, ..., `"10"`). |
#'    |is_overtime  |logical   |`TRUE` for an extra inning. |
#'    |home_pts     |integer   |Home runs in the inning: its last running score less the previous inning's. |
#'    |away_pts     |integer   |Away runs in the inning. |
#'    |home_cum     |integer   |Home running score at the end of the inning. |
#'    |away_cum     |integer   |Away running score at the end of the inning. |
#'
#'   `runs`: each side's largest unanswered run (home first).
#'
#'    |col_name         |type    |description |
#'    |:----------------|:-------|:-----------|
#'    |game_id          |integer |The game's `game_pk`. |
#'    |team_id          |integer |Team that scored the runs. |
#'    |points           |integer |Runs the side scored in a row with no run by the other side (a score correction stays in the run and counts against its side). Earliest on ties. |
#'    |start_order      |integer |`at_bat_index` of the run's first scoring plate appearance. |
#'    |end_order        |integer |`at_bat_index` of its last. |
#'    |start_period     |integer |Inning of the run's first score. |
#'    |end_period       |integer |Inning of the run's last score. |
#'    |home_score_after |integer |Home score at the end of the run. |
#'    |away_score_after |integer |Away score at the end of the run. |
#'
#'   `performers`: each side's top player by win probability added.
#'
#'    |col_name    |type      |description |
#'    |:-----------|:---------|:-----------|
#'    |game_id     |integer   |The game's `game_pk`. |
#'    |team_id     |integer   |Team of the top performer. |
#'    |player_id   |integer   |MLB player id. |
#'    |player_name |character |Always `NA`: the releases carry ids only. |
#'    |metric      |character |Always `wpa`. |
#'    |value       |double    |The player's WPA for his side, as batter and pitcher (0 for every player of a game without WPA, where the most plate appearances decide). |
#'
#' @seealso [load_mlb_wpa()] and [load_mlb_re24_matrix()] for two of the
#'   inputs.
#' @export
#' @examples
#' \donttest{
#' try({
#'   rel <- "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/"
#'   read_release <- function(file) readRDS(gzcon(url(paste0(rel, file))))
#'   pbp <- read_release("mlb_pbp/mlb_pbp_2023.rds")
#'   sched <- read_release("mlb_schedules/mlb_schedule_2023.rds")
#'   sched <- sched[sched$detailed_state == "Final" & sched$game_pk == 716356, ]
#'   story <- mlb_game_story(pbp, sched, load_mlb_wpa(2023), load_mlb_re24_matrix(2023))
#'   print(story$edges)
#'   story$moment[, c("period", "clock", "text", "wpa")]
#' })
#' }
mlb_game_story <- function(pbp, schedule, wpa, re24) {
  inputs <- list(
    pbp = as.data.frame(pbp), schedule = as.data.frame(schedule),
    wpa = as.data.frame(wpa), re24 = as.data.frame(re24)
  )
  for (k in names(.MLB_GS_REQUIRED)) {
    absent <- setdiff(.MLB_GS_REQUIRED[[k]], names(inputs[[k]]))
    if (length(absent)) {
      cli::cli_abort("{.arg {k}} is missing {length(absent)} column{?s}: {.field {absent}}.")
    }
  }
  # pbp and schedule key on game_pk: check it under the shared name
  for (k in c("pbp", "schedule")) inputs[[k]]$game_id <- inputs[[k]]$game_pk
  keyed <- .gs_drop_na_ids(inputs[c("pbp", "schedule", "wpa")])
  games <- .mlb_gs_games(keyed$schedule, keyed$pbp)
  if (!nrow(games)) return(.gs_empty())
  st <- .mlb_gs_states(keyed$pbp, inputs$re24, games, call = rlang::current_env())
  st$wpa <- .mlb_gs_wpa(keyed$wpa, st)
  .gs_core(games, .mlb_gs_edges(st, games), .mlb_gs_plays(st), .mlb_gs_players(st))
}

# ---- the baseball adapter: plate appearances onto the core's four inputs ----

# `wpa` on the plate appearance that made it, one value per row of `st`. A value past
# the game's last PA marks a file that keys each PA's WPA to the next index.
.mlb_gs_wpa <- function(w, st) {
  gid <- .gs_int(w$game_id)
  idx <- .gs_int(w$at_bat_index)
  val <- as.double(w$wpa)
  known <- !is.na(st$at_bat_index)
  last <- tapply(st$at_bat_index[known], st$game_id[known], max)
  closing <- (idx > last[as.character(gid)] & !is.na(val)) %in% TRUE
  idx <- idx - as.integer(gid %in% gid[closing])
  val[match(paste(st$game_id, st$at_bat_index), paste(gid, idx))]
}

.MLB_GS_REQUIRED <- list(
  pbp = c(
    "game_pk", "at_bat_index", "inning", "half_inning", "outs", "home_score", "away_score",
    "post_on_first_id", "post_on_second_id", "post_on_third_id", "batter_id", "pitcher_id",
    "event", "description"
  ),
  schedule = c("game_pk", "season", "home_team_id", "away_team_id", "home_score", "away_score"),
  wpa = c("game_id", "at_bat_index", "wpa"),
  re24 = c("season", "base_state", "outs", "re")
)
.MLB_GS_POST_ON <- c("post_on_first_id", "post_on_second_id", "post_on_third_id")
.MLB_GS_HITS <- c("Single", "Double", "Triple", "Home Run")
.MLB_GS_EDGES <- c(starting_pitching = "accounting", bullpen = "accounting", home_runs = "split", risp_hits = "split")

#' One row per game in both the schedule and the pbp (the first schedule row of a game)
#' @keywords internal
#' @noRd
.mlb_gs_games <- function(schedule, pbp) {
  g <- data.frame(
    game_id = .gs_int(schedule$game_pk),
    season = .gs_int(schedule$season),
    home_team_id = .gs_int(schedule$home_team_id),
    away_team_id = .gs_int(schedule$away_team_id),
    home_score = .gs_int(schedule$home_score),
    away_score = .gs_int(schedule$away_score)
  )
  g <- g[!duplicated(g$game_id) & g$game_id %in% .gs_int(pbp$game_pk), , drop = FALSE]
  g$regulation_periods <- rep(9L, nrow(g))
  rownames(g) <- NULL
  g
}

#' `x` shifted one row within each group `g` (row order within a group), `fill`
#' at the group's edge: the previous row, or the next with `lead = TRUE`
#' @keywords internal
#' @noRd
.mlb_gs_shift <- function(x, g, fill, lead = FALSE) {
  n <- length(x)
  if (!n) return(x)
  o <- order(.gs_gid(g))
  xs <- x[o]
  gs <- g[o]
  brk <- gs[-1L] != gs[-n]
  y <- if (lead) c(xs[-1L], fill) else c(fill, xs[-n])
  y[if (lead) c(brk, TRUE) else c(TRUE, brk)] <- fill
  out <- x
  out[o] <- y
  out
}

#' Each group's (`g`) `f` of `x` (NA where the group has none), for every row
#' @keywords internal
#' @noRd
.mlb_gs_by <- function(x, g, f) {
  gi <- .gs_gid(g)
  .gs_agg(x, gi, function(v) if (all(is.na(v))) NA_integer_ else f(v, na.rm = TRUE), NA_integer_)[gi]
}

#' Each plate appearance of the games with its base-out state before it, the
#' runs it scored, its batting and fielding team, the side's starter and its RE24
#' @keywords internal
#' @noRd
.mlb_gs_states <- function(pbp, re24, games, call = rlang::caller_env()) {
  # a game collected twice repeats every PA key: count it once
  p <- pbp[!duplicated(paste(.gs_int(pbp$game_pk), .gs_int(pbp$at_bat_index))), , drop = FALSE]
  x <- data.frame(
    game_id = .gs_int(p$game_pk),
    inning = .gs_int(p$inning),
    half = as.character(p$half_inning),
    at_bat_index = .gs_int(p$at_bat_index),
    outs = .gs_int(p$outs),
    home_score = .gs_int(p$home_score),
    away_score = .gs_int(p$away_score),
    batter_id = .gs_int(p$batter_id),
    pitcher_id = .gs_int(p$pitcher_id),
    event = as.character(p$event),
    description = as.character(p$description),
    stringsAsFactors = FALSE
  )
  o <- order(x$game_id, x$at_bat_index, na.last = FALSE)
  post <- lapply(.MLB_GS_POST_ON, function(col) .gs_int(p[[col]])[o])
  x <- x[o, , drop = FALSE]
  half <- paste(x$game_id, x$inning, x$half)
  on <- lapply(post, function(v) as.integer(!is.na(v)))
  first <- (x$at_bat_index == .mlb_gs_by(x$at_bat_index, half, min)) %in% TRUE
  # the extra-inning automatic runner: after the half's first PA a base is held by someone other than the batter
  placed <- Reduce(`|`, lapply(post, function(v) !is.na(v) & (v != x$batter_id) %in% TRUE))
  pre <- lapply(on, .mlb_gs_shift, g = half, fill = 0L)
  pre[[2]] <- ifelse(first & placed, 1L, pre[[2]])
  x$outs_start <- .mlb_gs_shift(x$outs, half, 0L)
  total <- x$home_score + x$away_score
  # the score carries across half-innings: the change since the game's previous PA
  x$runs_on_play <- total - .mlb_gs_shift(total, x$game_id, 0L)
  x$base_state <- paste0(
    ifelse(pre[[1]] == 1L, "1", "_"), ifelse(pre[[2]] == 1L, "2", "_"), ifelse(pre[[3]] == 1L, "3", "_")
  )
  # the pbp has no runner movements: a runner who scores or is put out on the half's first PA shows only
  # through that PA's result (runs beyond a home run's one, outs beyond the batter's), past the 9th
  hr <- x$event %in% "Home Run"
  batter_on <- Reduce(`|`, lapply(post, function(v) (v == x$batter_id) %in% TRUE))
  batter_out <- ifelse(hr | batter_on, 0L, 1L)
  implied <- (x$runs_on_play > as.integer(hr)) | (x$outs > batter_out)
  auto <- (first & x$inning > 9L & x$base_state == "___" & implied %in% TRUE) %in% TRUE
  x$base_state[auto] <- "_2_"
  # only the games in both the schedule and the pbp
  x <- x[x$game_id %in% games$game_id, , drop = FALSE]
  half <- paste(x$game_id, x$inning, x$half)
  gi <- match(x$game_id, games$game_id)
  x$season <- games$season[gi]
  x$home_team_id <- games$home_team_id[gi]
  x$away_team_id <- games$away_team_id[gi]
  re <- data.frame(
    season = .gs_int(re24$season), base_state = as.character(re24$base_state),
    outs = .gs_int(re24$outs), re = as.double(re24$re), stringsAsFactors = FALSE
  )
  re <- re[!is.na(re$season) & !is.na(re$base_state) & !is.na(re$outs), , drop = FALSE]
  key_ok <- !is.na(x$season) & !is.na(x$outs_start)
  x$re <- ifelse(
    key_ok,
    re$re[match(paste(x$season, x$base_state, x$outs_start), paste(re$season, re$base_state, re$outs))],
    NA_real_
  )
  missing <- sort(setdiff(unique(x$season[!is.na(x$season)]), re$season))
  if (length(missing)) {
    seasons <- as.character(missing)
    cli::cli_abort(
      "{.arg re24} has no run expectancy for season{?s} {seasons}: pass {.fn load_mlb_re24_matrix} for {?it/them}.",
      call = call
    )
  }
  if (anyNA(x$re)) {
    # a state the matrix lacks would count as 0 in the staff sums
    cli::cli_abort(
      "{.arg re24} has no run expectancy for some plate appearances' base-out states: pass a full {.fn load_mlb_re24_matrix}.",
      call = call
    )
  }
  # the state after a PA is the next PA's; after the half's last PA it is worth 0
  last <- (x$at_bat_index == .mlb_gs_by(x$at_bat_index, half, max)) %in% TRUE
  x$re_end <- ifelse(last, 0, .mlb_gs_shift(x$re, half, NA_real_, lead = TRUE))
  top <- x$half %in% "top"
  x$bat_team_id <- ifelse(top, x$away_team_id, x$home_team_id)
  x$field_team_id <- ifelse(top, x$home_team_id, x$away_team_id)
  x$re24 <- x$re_end - x$re + x$runs_on_play
  # a side's starter: the first pitcher it used
  side <- paste(x$game_id, x$field_team_id)
  used <- !is.na(x$pitcher_id)
  firsts <- used & !duplicated(ifelse(used, side, NA_character_), incomparables = NA)
  x$starter <- x$pitcher_id[firsts][match(side, side[firsts])]
  rownames(x) <- NULL
  x
}

#' Sums of `cols` by game and team over the rows `keep`, as a lookup keyed
#' `"game team"`
#' @keywords internal
#' @noRd
.mlb_gs_sums <- function(st, keep, team, value, points) {
  k <- paste(st$game_id, team)[keep]
  s <- rowsum(cbind(value = value[keep], points = points[keep]), k, reorder = FALSE, na.rm = TRUE)
  list(key = rownames(s), value = unname(s[, "value"]), points = unname(s[, "points"]))
}

#' The staffs' runs saved and the two run splits, for both sides of every game
#' @keywords internal
#' @noRd
.mlb_gs_edges <- function(st, games) {
  starter <- (st$pitcher_id == st$starter) %in% TRUE
  saved <- -st$re24
  runs <- as.double(st$runs_on_play)
  risp <- (grepl("2", st$base_state, fixed = TRUE) | grepl("3", st$base_state, fixed = TRUE)) &
    st$event %in% .MLB_GS_HITS
  found <- list(
    starting_pitching = .mlb_gs_sums(st, starter, st$field_team_id, saved, saved),
    bullpen = .mlb_gs_sums(st, !starter, st$field_team_id, saved, saved),
    home_runs = .mlb_gs_sums(st, st$event %in% "Home Run", st$bat_team_id, runs, runs),
    risp_hits = .mlb_gs_sums(st, risp, st$bat_team_id, rep(1, nrow(st)), runs)
  )
  teams <- data.frame(
    game_id = c(games$game_id, games$game_id),
    team_id = c(games$home_team_id, games$away_team_id)
  )
  out <- lapply(seq_along(.MLB_GS_EDGES), function(i) {
    f <- found[[names(.MLB_GS_EDGES)[[i]]]]
    j <- match(paste(teams$game_id, teams$team_id), f$key)
    data.frame(
      teams,
      edge = names(.MLB_GS_EDGES)[[i]], edge_order = i - 1L, kind = .MLB_GS_EDGES[[i]], unit = "runs",
      value = ifelse(is.na(j), 0, f$value[j]), points = ifelse(is.na(j), 0, f$points[j]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out)
}

#' The plate appearances in the core's play columns; an extra inning keeps its number
#' @keywords internal
#' @noRd
.mlb_gs_plays <- function(st) {
  data.frame(
    game_id = st$game_id,
    play_id = st$at_bat_index,
    order = st$at_bat_index,
    period = st$inning,
    clock = st$half,
    team_id = st$bat_team_id,
    text = ifelse(is.na(st$description), st$event, st$description),
    home_score = st$home_score,
    away_score = st$away_score,
    wpa = st$wpa,
    period_label = as.character(st$inning),
    stringsAsFactors = FALSE
  )
}

#' Each batter's and pitcher's WPA for his side (ties: plate appearances)
#' @keywords internal
#' @noRd
.mlb_gs_players <- function(st) {
  bat_wpa <- ifelse((st$bat_team_id == st$home_team_id) %in% TRUE, st$wpa, -st$wpa)
  x <- data.frame(
    game_id = c(st$game_id, st$game_id),
    team_id = c(st$bat_team_id, st$field_team_id),
    player_id = c(st$batter_id, st$pitcher_id),
    w = c(bat_wpa, -bat_wpa)
  )
  x <- x[!is.na(x$player_id), , drop = FALSE]
  k <- paste(x$game_id, x$team_id, x$player_id)
  first <- !duplicated(k)
  s <- rowsum(cbind(value = x$w, tiebreak = 1), k, reorder = FALSE, na.rm = TRUE)
  data.frame(
    x[first, c("game_id", "team_id", "player_id")],
    player_name = NA_character_,
    metric = "wpa",
    value = unname(s[, "value"]),
    tiebreak = unname(s[, "tiebreak"]),
    stringsAsFactors = FALSE
  )
}
