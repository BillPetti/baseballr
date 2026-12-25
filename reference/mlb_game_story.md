# **How the winner won it: an MLB game story in runs**

Turns the released plate appearances of one or many MLB games into six
tidy frames that explain the result: the winner's edges in runs, the
plate appearance that swung the game, the score by inning, each side's
largest unanswered run and each side's top player by win probability
added. It returns the same frames, column for column, as
sportsdataverse-py's `mlb_game_story()`, and a parity test replays that
function's output on real games.

A plate appearance's **RE24** is the run expectancy of the base-out
state after it, less the state before it, plus the runs it scored (the
state after the half-inning's last plate appearance is worth 0). The
state before each plate appearance is the previous one's bases and outs
within the half-inning (empty, 0 outs at its start). An extra
half-inning's automatic runner starts on 2nd where the plate appearances
show him: after the half's first plate appearance a base is held by
someone other than the batter, or (past the 9th) that plate appearance
scored more runs than a home run's one, or made more outs than the
batter's own.

**Accounting** edges are `starting_pitching` and `bullpen`: the RE24
each staff allowed, negated (runs saved against expectation); a side's
starter is the first pitcher it used. Together they are the winner's
batting RE24 less the loser's: the margin, less the run expectancy of an
empty-base, no-out start for each half-inning the winner batted beyond
the loser (a home win that skips the bottom of the 9th), so close to the
margin, not equal to it.

**Split** edges are `home_runs` (value and points: the runs scored on
home runs) and `risp_hits` (value: hits with a runner on 2nd or 3rd;
points: the runs scored on those plate appearances).

The moment is the plate appearance with the largest absolute WPA
(earliest on ties); with no WPA, the winner's first score after the last
plate appearance it was level or behind after. `mlb_wpa` files published
before the win probability added fix of December 2026 key a plate
appearance's WPA to the next one's `at_bat_index`, with the last one's
on a closing row past the game's end: such a game is recognized by that
row and its values are moved back to the plate appearances that made
them. The top performer is the player with the most WPA as batter (his
side's view) and as pitcher (the other side's WPA, negated); ties go to
the player with more plate appearances. The releases carry ids, not
names, so `player_name` is `NA`.

The periods are innings rebuilt from the running score, so
`periods_agree` is `FALSE` when the plate appearances end on another
score than the schedule's final. Extra innings keep their number
(`"10"`) and are overtime.

## Usage

``` r
mlb_game_story(pbp, schedule, wpa, re24)
```

## Arguments

- pbp:

  The plate appearances of one or many games, one row per plate
  appearance, from the `mlb_pbp` sportsdataverse-data release
  (`https://github.com/sportsdataverse/sportsdataverse-data/releases/download/mlb_pbp/mlb_pbp_<season>.rds`,
  or `.parquet`). Needs `game_pk`, `at_bat_index`, `inning`,
  `half_inning`, `outs` (after the plate appearance), `home_score`,
  `away_score` (after it), `post_on_first_id`, `post_on_second_id`,
  `post_on_third_id`, `batter_id`, `pitcher_id`, `event` and
  `description`. A plate appearance listed twice under the same
  `game_pk` and `at_bat_index` counts once. Pass complete games: `wpa`
  is lined up by each game's last plate appearance.

- schedule:

  The games' schedule rows, from the `mlb_schedules` release
  (`.../releases/download/mlb_schedules/mlb_schedule_<season>.rds`).
  Needs `game_pk`, `season`, `home_team_id`, `away_team_id`,
  `home_score` and `away_score` (the final). Keep the finished games
  (`detailed_state` `"Final"`); a game without both finals is dropped.

- wpa:

  The games' win probability added, as returned by
  [`load_mlb_wpa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md).
  Needs `game_id`, `at_bat_index` and `wpa` (the home win probability
  change).

- re24:

  The run expectancy by base-out state for the games' seasons, as
  returned by
  [`load_mlb_re24_matrix()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md).
  Needs `season`, `base_state`, `outs` and `re`.

## Value

A named list of six tibbles, each sorted by `game_id`. Only games in
both `pbp` and `schedule` are kept. Rows without a game key (`game_pk`
in `pbp` and `schedule`, `game_id` in `wpa`) are dropped with a warning.
It aborts when `re24` has no run expectancy for one of the games'
seasons, or for a plate appearance's base-out state.

`summary`: one row per game.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's MLB Stats API `game_pk`. |
| home_team_id | integer | Home team's MLB team id. |
| away_team_id | integer | Away team's MLB team id. |
| home_score | integer | Home team's final runs from the schedule. |
| away_score | integer | Away team's final runs from the schedule. |
| winner_team_id | integer | Winning team's id; `NA` on a tie. |
| loser_team_id | integer | Losing team's id; `NA` on a tie. |
| margin | integer | Winner's final runs less the loser's. |
| decided | logical | `TRUE` when the game has a winner. |
| periods_agree | logical | `TRUE` when the inning sums (from the running score) equal the schedule's final; `FALSE` flags plate appearances that end on another score. |
| n_periods | integer | Innings played, extra innings included. |
| overtime | logical | `TRUE` when the game went past the 9th. |
| pbp_partial | logical | Always `FALSE` for MLB; kept so the frame matches sportsdataverse-py's, where it marks games told on plays that stop short of the final. It does not mean the plate appearances are complete: `periods_agree` is `FALSE` when they end on another score, but a game missing only scoreless ones still reads `TRUE` there. |

`edges`: one row per game and edge, ranked.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's `game_pk`. |
| winner_team_id | integer | Winning team's id (`NA` on a tie). |
| loser_team_id | integer | Losing team's id (`NA` on a tie). |
| edge | character | Edge name. Accounting: `starting_pitching`, `bullpen`. Splits: `home_runs`, `risp_hits`. |
| kind | character | `accounting` for the two staffs' runs saved, which come to close to the margin; `split` for the overlapping run cuts. |
| unit | character | Always `runs`. |
| winner_value | double | Winner's value: runs saved for a staff, runs on home runs, hits with a runner in scoring position. |
| loser_value | double | Loser's value. |
| points_worth | double | The winner's runs from the edge less the loser's; positive favours the winner. |
| rank | integer | Rank of the edge within the game by `points_worth`, 1 = largest; equal worths keep the edge list's order. |

`moment`: the plate appearance that swung each game.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's `game_pk`. |
| play_id | integer | The plate appearance's `at_bat_index`. |
| order | integer | The same `at_bat_index` (the game's plate-appearance order, from 0). |
| period | integer | Inning of the plate appearance. |
| clock | character | Half of the inning: `top` or `bottom`. |
| team_id | integer | Batting team. |
| text | character | The plate appearance's `description` (else its `event`). |
| wpa | double | Home win probability after the plate appearance less before it (`NA` for a deciding score). |
| winner_wpa | double | The same change from the winner's side (`NA` on a tie). |
| home_score | integer | Home runs after the plate appearance. |
| away_score | integer | Away runs after the plate appearance. |
| rule | character | `max_abs_wpa`: the largest absolute WPA (earliest on ties); `deciding_score` where no plate appearance has one: the winner's first score after it was last level or behind, so it leads from there to the end. |

`periods`: one row per game and inning.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's `game_pk`. |
| period | integer | Inning, from 1. |
| period_label | character | The inning's number (`"1"`, ..., `"10"`). |
| is_overtime | logical | `TRUE` for an extra inning. |
| home_pts | integer | Home runs in the inning: its last running score less the previous inning's. |
| away_pts | integer | Away runs in the inning. |
| home_cum | integer | Home running score at the end of the inning. |
| away_cum | integer | Away running score at the end of the inning. |

`runs`: each side's largest unanswered run (home first).

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's `game_pk`. |
| team_id | integer | Team that scored the runs. |
| points | integer | Runs the side scored in a row with no run by the other side (a score correction stays in the run and counts against its side). Earliest on ties. |
| start_order | integer | `at_bat_index` of the run's first scoring plate appearance. |
| end_order | integer | `at_bat_index` of its last. |
| start_period | integer | Inning of the run's first score. |
| end_period | integer | Inning of the run's last score. |
| home_score_after | integer | Home score at the end of the run. |
| away_score_after | integer | Away score at the end of the run. |

`performers`: each side's top player by win probability added.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's `game_pk`. |
| team_id | integer | Team of the top performer. |
| player_id | integer | MLB player id. |
| player_name | character | Always `NA`: the releases carry ids only. |
| metric | character | Always `wpa`. |
| value | double | The player's WPA for his side, as batter and pitcher (0 for every player of a game without WPA, where the most plate appearances decide). |

## See also

[`load_mlb_wpa()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
and
[`load_mlb_re24_matrix()`](https://billpetti.github.io/baseballr/reference/mlb_model_loaders.md)
for two of the inputs.

## Examples

``` r
# \donttest{
try({
  rel <- "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/"
  read_release <- function(file) readRDS(gzcon(url(paste0(rel, file))))
  pbp <- read_release("mlb_pbp/mlb_pbp_2023.rds")
  sched <- read_release("mlb_schedules/mlb_schedule_2023.rds")
  sched <- sched[sched$detailed_state == "Final" & sched$game_pk == 716356, ]
  story <- mlb_game_story(pbp, sched, load_mlb_wpa(2023), load_mlb_re24_matrix(2023))
  print(story$edges)
  story$moment[, c("period", "clock", "text", "wpa")]
})
#> # A tibble: 4 × 10
#>   game_id winner_team_id loser_team_id edge     kind  unit  winner_value
#>     <int>          <int>         <int> <chr>    <chr> <chr>        <dbl>
#> 1  716356            135           145 bullpen  acco… runs          3.45
#> 2  716356            135           145 home_ru… split runs          0   
#> 3  716356            135           145 risp_hi… split runs          1   
#> 4  716356            135           145 startin… acco… runs          2.60
#> # ℹ 3 more variables: loser_value <dbl>, points_worth <dbl>, rank <int>
#> # A tibble: 1 × 4
#>   period clock  text                                                 wpa
#>    <int> <chr>  <chr>                                              <dbl>
#> 1     10 bottom Zach Remillard singles on a ground ball to right … 0.261
# }
```
