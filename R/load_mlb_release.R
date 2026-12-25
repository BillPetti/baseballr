# Loaders for the MLB play-by-play releases built by sportsdataverse/baseballr-data
# from the MLB Stats API game feeds (tags mlb_pbp, mlb_pitches, mlb_runners,
# mlb_schedules) and Baseball Savant (tag mlb_statcast) on the
# sportsdataverse-data GitHub releases. Same assets as sportsdataverse-py's
# load_mlb_{pbp,pitches,runners,schedule,statcast}(): sportsdataverse-py reads the
# .parquet, these read the .rds of the same release and season.
# test-load_parity_sdvpy.R checks the two agree.

#' @title
#' **Load MLB play-by-play (one row per plate appearance) from the SportsDataverse data repo**
#' @rdname load_mlb_pbp
#' @description One row per plate appearance of every MLB game in a season,
#'   from the MLB Stats API game feed, published per season to the `mlb_pbp`
#'   release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   `game_pk` and `at_bat_index` join it to [load_mlb_pitches()] and
#'   [load_mlb_runners()]; `game_pk` joins it to [load_mlb_schedule()].
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 1988)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name          |types     |description |
#'    |:-----------------|:---------|:-----------|
#'    |game_pk           |integer   |statsapi game identifier; the join key to every other MLB release. |
#'    |at_bat_index      |integer   |Zero-based index of the plate appearance within the game; joins to mlb_pitches and mlb_runners. |
#'    |inning            |integer   |Inning number, counting from 1; extra innings continue the sequence. |
#'    |half_inning       |character |`top` or `bottom`. |
#'    |batter_id         |integer   |statsapi person id of the batter. |
#'    |pitcher_id        |integer   |statsapi person id of the pitcher. |
#'    |event_type        |character |Machine-readable plate-appearance outcome (e.g. `single`, `strikeout`, `field_out`). |
#'    |event             |character |Human-readable outcome of the plate appearance. |
#'    |description       |character |Narrative text for the plate appearance. |
#'    |rbi               |integer   |Runs batted in credited to this plate appearance. |
#'    |away_score        |integer   |Away score AFTER the plate appearance. |
#'    |home_score        |integer   |Home score AFTER the plate appearance. |
#'    |is_scoring_play   |logical   |Whether the plate appearance scored a run. |
#'    |outs              |integer   |Outs recorded after the plate appearance. |
#'    |start_time        |character |UTC timestamp when the plate appearance began; null in older seasons. |
#'    |end_time          |character |UTC timestamp when the plate appearance ended; null in older seasons. |
#'    |post_on_first_id  |integer   |Person id on first base after the plate appearance; null when unoccupied. |
#'    |post_on_second_id |integer   |Person id on second base after the plate appearance; null when unoccupied. |
#'    |post_on_third_id  |integer   |Person id on third base after the plate appearance; null when unoccupied. |
#'    |game_type         |character |`R` regular season; `F` wild card, `D` division series, `L` league championship series, `W` World Series. |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_pbp(2020))
#' }
load_mlb_pbp <- function(seasons = most_recent_mlb_season(), ...,
                         dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_pbp", "mlb_pbp", 1988,
    "MLB play-by-play from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @title
#' **Load MLB pitches (one row per pitch) from the SportsDataverse data repo**
#' @rdname load_mlb_pitches
#' @description One row per pitch of every
#'   MLB game in a season, from the MLB Stats API game feed, published per
#'   season to the `mlb_pitches` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   `game_pk` and `at_bat_index` join it to [load_mlb_pbp()].
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 1988)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name         |types     |description |
#'    |:----------------|:---------|:-----------|
#'    |game_pk          |integer   |statsapi game identifier; the join key to every other MLB release. |
#'    |at_bat_index     |integer   |Zero-based index of the plate appearance within the game; joins to mlb_pbp and mlb_runners. |
#'    |pitch_number     |integer   |One-based pitch number within the plate appearance. |
#'    |batter_id        |integer   |statsapi person id of the batter. |
#'    |pitcher_id       |integer   |statsapi person id of the pitcher. |
#'    |pitch_type       |character |Classified pitch-type code (FF, SL, CH, ...). statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
#'    |pitch_name       |character |Human-readable pitch type. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
#'    |call_code        |character |Umpire call code (B, C, S, X, ...). |
#'    |call_description |character |Human-readable umpire call. |
#'    |balls            |integer   |Ball count BEFORE the pitch. |
#'    |strikes          |integer   |Strike count BEFORE the pitch. |
#'    |outs             |integer   |Outs BEFORE the pitch. |
#'    |start_speed      |numeric   |Release speed in mph. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
#'    |end_speed        |numeric   |Speed crossing the plate in mph. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
#'    |spin_rate        |numeric   |Spin rate in rpm. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
#'    |extension        |numeric   |Release extension toward the plate in feet. Later than the rest of `pitchData`: measured 0% through 2016 and ~100% from 2017, so it is null for the 2007-2016 PITCHf/x seasons that do carry speed and spin. |
#'    |px               |numeric   |Horizontal location crossing the plate in feet from the plate's centre, catcher's view. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
#'    |pz               |numeric   |Height crossing the plate in feet above the ground. statsapi `pitchData`, measured fill: ~0% before 2007, 45.7% in 2007 (mid-season PITCHf/x rollout across ballparks), 96.6% in 2008, ~100% from 2015. Null for pitches the system never tracked. |
#'    |sz_top           |numeric   |Top of the batter's strike zone in feet. Derived from the batter, not `pitchData`, so it is populated back to 1988. |
#'    |sz_bot           |numeric   |Bottom of the batter's strike zone in feet. Derived from the batter, not `pitchData`, so it is populated back to 1988. |
#'    |launch_speed     |numeric   |Exit velocity off the bat in mph. statsapi `hitData`, Statcast-era and batted balls only: null before 2015 and ~17% populated after, which is the share of pitches put in play rather than a coverage gap. |
#'    |launch_angle     |numeric   |Vertical launch angle in degrees. statsapi `hitData`, Statcast-era and batted balls only: null before 2015 and ~17% populated after, which is the share of pitches put in play rather than a coverage gap. |
#'    |total_distance   |numeric   |Batted-ball distance travelled in feet. statsapi `hitData`, Statcast-era and batted balls only: null before 2015 and ~17% populated after, which is the share of pitches put in play rather than a coverage gap. |
#'    |trajectory       |character |Batted-ball trajectory (`ground_ball`, `line_drive`, `fly_ball`, `popup`). Legacy scorer field, batted balls only: ~20% populated in every season back to 1988, and present long before Statcast. |
#'    |hardness         |character |Scorer's contact-quality grade (`soft`, `medium`, `hard`). Legacy scorer field, batted balls only: ~20% populated in every season back to 1988, and present long before Statcast. |
#'    |abs_challenge_team_id |integer |MLB team id of the team that challenged this pitch's ball or strike call (MLB's Automated Ball-Strike, or ABS, challenge system). `NA` when the feed records no challenge. Regular-season and postseason games have challenges from 2026. |
#'    |abs_challenge_player_id |integer |MLB player id of the batter, pitcher or catcher who challenged the call; `NA` when the feed records no challenge. |
#'    |abs_challenge_overturned |logical |`TRUE` when the challenge changed the call, `FALSE` when the call stood, `NA` when the feed records no challenge. `call_code` is the call after the challenge. |
#'    |is_placeholder   |logical   |`TRUE` for each pitch of a plate appearance whose pitches look made up in MLB's own feed (1988 to 1999 only): one for a ball in play, three swinging strikes for a strikeout, four balls for a walk, in a long run of such plate appearances or through a 1999 game's extra innings. Intentional walks and hit batters among them are marked too. This is a SportsDataverse rule, not an MLB field; `FALSE` means the rule did not find it. Leave these rows out of pitch counts. |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_pitches(2020))
#' }
load_mlb_pitches <- function(seasons = most_recent_mlb_season(), ...,
                             dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_pitches", "mlb_pitches", 1988,
    "MLB pitches from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @title
#' **Load MLB runner movements from the SportsDataverse data repo**
#' @rdname load_mlb_runners
#' @description One row per runner movement (including the batter's own) of
#'   every MLB game in a season, from the MLB Stats API game feed, published
#'   per season to the `mlb_runners` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   `game_pk` and `at_bat_index` join it to [load_mlb_pbp()].
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 1988)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name               |types     |description |
#'    |:----------------------|:---------|:-----------|
#'    |game_pk                |integer   |statsapi game identifier; the join key to every other MLB release. |
#'    |at_bat_index           |integer   |Zero-based index of the plate appearance within the game; joins to mlb_pbp and mlb_pitches. |
#'    |runner_id              |integer   |statsapi person id of the baserunner. |
#'    |origin_base            |character |Base the runner occupied when the plate appearance began; null for the batter. |
#'    |start_base             |character |Base the runner started this movement from; null when the movement begins at the plate. |
#'    |end_base               |character |Base the runner finished on; null when retired or when scoring is recorded by `is_scoring_event`. |
#'    |out_base               |character |Base at which the runner was retired; null when not retired. |
#'    |is_out                 |logical   |Whether the runner was retired on this movement. |
#'    |out_number             |integer   |Which out of the half-inning this retirement was; null when not retired. |
#'    |event                  |character |Human-readable event that caused the movement. |
#'    |event_type             |character |Machine-readable event that caused the movement. |
#'    |movement_reason        |character |statsapi reason code for a movement not caused by the plate appearance itself (e.g. `r_stolen_base_2b`). |
#'    |is_scoring_event       |logical   |Whether this movement scored a run. |
#'    |rbi                    |logical   |Whether the run was credited as an RBI to the batter. |
#'    |earned                 |logical   |Whether the run was earned against the responsible pitcher. |
#'    |responsible_pitcher_id |integer   |statsapi person id of the pitcher charged with the runner. |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_runners(2020))
#' }
load_mlb_runners <- function(seasons = most_recent_mlb_season(), ...,
                             dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_runners", "mlb_runners", 1988,
    "MLB runner movements from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @title
#' **Load the MLB schedule from the SportsDataverse data repo**
#' @rdname load_mlb_schedule
#' @description One row per scheduled MLB game in a season (spring
#'   training, exhibition, regular season and postseason, including cancelled
#'   and postponed games), from the MLB Stats API schedule, published per
#'   season to the `mlb_schedules` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 1988)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name           |types     |description |
#'    |:------------------|:---------|:-----------|
#'    |game_pk            |integer   |statsapi game identifier; the join key to every other MLB release. |
#'    |game_date          |character |Official game date (YYYY-MM-DD, local to the venue). |
#'    |game_datetime      |character |Scheduled first-pitch time as an ISO-8601 UTC timestamp string (e.g. `2024-02-22T20:10:00Z`). |
#'    |season             |integer   |MLB season year the game belongs to (the asset's season). |
#'    |game_type          |character |statsapi game-type code (`R` regular season, `S` spring training, `E` exhibition, `A` All-Star, `F`/`D`/`L`/`W` wild card / division series / LCS / World Series). |
#'    |status_code        |character |MLB Stats API status code: `F*` final (`FO`, `FR`, `FG` a game completed early), `C*` cancelled, `D*` postponed. |
#'    |detailed_state     |character |Detailed game status (e.g. `Final`, `Completed Early`, `Postponed`, `Cancelled`). |
#'    |abstract_state     |character |Coarse game state (`Preview`, `Live` or `Final`). |
#'    |home_team_id       |integer   |MLB Stats API team id of the home team. |
#'    |home_team_name     |character |Home team name. |
#'    |home_score         |integer   |Home team's final run total (null for a game not yet played). |
#'    |away_team_id       |integer   |MLB Stats API team id of the away team. |
#'    |away_team_name     |character |Away team name. |
#'    |away_score         |integer   |Away team's final run total (null for a game not yet played). |
#'    |venue_id           |integer   |MLB Stats API venue id. |
#'    |venue_name         |character |Venue name. |
#'    |double_header      |character |`Y` when the game is part of a doubleheader, `N` otherwise. |
#'    |game_number        |integer   |Game number within the day for the teams (2 for the second game of a doubleheader). |
#'    |series_description |character |Series or phase of the season (e.g. `Spring Training`, `Regular Season`, `AL Wild Card Series`). |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_schedule(2020))
#' }
load_mlb_schedule <- function(seasons = most_recent_mlb_season(), ...,
                              dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_schedules", "mlb_schedule", 1988,
    "MLB schedule from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename)
}

#' @title
#' **Load a season of Statcast pitches from the SportsDataverse data repo**
#' @rdname load_mlb_statcast
#' @description Every Statcast pitch of a season, as Baseball Savant's search
#'   CSV returns it (the [statcast_search()] columns), published per season to
#'   the `mlb_statcast` release tag on the
#'   [sportsdataverse-data releases](https://github.com/sportsdataverse/sportsdataverse-data/releases).
#'   One download replaces a season of week-by-week [statcast_search()] calls.
#'   The runner ids `on_1b`, `on_2b` and `on_3b` are returned as integers (the
#'   release stores them as doubles), as sportsdataverse-py does.
#' @inheritParams mlb_model_loaders
#' @param seasons A vector of 4-digit seasons, or `TRUE` for every published
#'   season. (Min: 2015)
#' @return A `baseballr_data` tibble:
#'
#'    |col_name                                 |types     |description |
#'    |:----------------------------------------|:---------|:-----------|
#'    |pitch_type                               |character |Abbreviation of the pitch type thrown (e.g. FF, SL, CH). |
#'    |game_date                                |character |Date the game was played. |
#'    |release_speed                            |numeric   |Pitch velocity out of the hand (mph). |
#'    |release_pos_x                            |numeric   |Horizontal release position of the ball, catcher's perspective (feet). |
#'    |release_pos_z                            |numeric   |Vertical release position of the ball, catcher's perspective (feet). |
#'    |player_name                              |character |Batter name, `Last, First` (Baseball Savant's batter-side `player_name`). |
#'    |batter                                   |integer   |MLBAM ID for the batter. |
#'    |pitcher                                  |integer   |MLBAM player id of the pitcher. |
#'    |events                                   |character |Plate-appearance result on the pitch that ended it (e.g. `single`, `strikeout`, `walk`); null on every other pitch. |
#'    |description                              |character |Pitch outcome (e.g. `ball`, `called_strike`, `swinging_strike`, `foul`, `hit_into_play`). |
#'    |spin_dir                                 |numeric   |Deprecated spin direction field, no longer populated. |
#'    |spin_rate_deprecated                     |numeric   |Deprecated legacy spin-rate field, no longer populated. |
#'    |break_angle_deprecated                   |numeric   |Deprecated legacy break-angle field, no longer populated. |
#'    |break_length_deprecated                  |numeric   |Deprecated legacy break-length field, no longer populated. |
#'    |zone                                     |numeric   |Strike-zone region the pitch crossed (1-14 Gameday zone). |
#'    |des                                      |character |Full text description of the play. |
#'    |game_type                                |character |Game-type code; spring training (`S`) and exhibition (`E`) games are included alongside `R` and the postseason. |
#'    |stand                                    |character |Side of the plate the batter is standing (L or R). |
#'    |p_throws                                 |character |Hand the pitcher throws with (L or R). |
#'    |home_team                                |character |Home team abbreviation (e.g. `SF`). |
#'    |away_team                                |character |Away team abbreviation (e.g. `LAD`). |
#'    |type                                     |character |Pitch result class -- `B` ball, `S` strike (including fouls), `X` ball in play. |
#'    |hit_location                             |numeric   |Fielder position number that fielded the ball. |
#'    |bb_type                                  |character |Batted-ball type (ground_ball, line_drive, fly_ball, popup). |
#'    |balls                                    |integer   |Ball count before the pitch. |
#'    |strikes                                  |integer   |Strike count before the pitch. |
#'    |game_year                                |integer   |Season year of the game. |
#'    |pfx_x                                    |numeric   |Horizontal pitch movement from the catcher's perspective (feet). |
#'    |pfx_z                                    |numeric   |Vertical pitch movement from the catcher's perspective (feet). |
#'    |plate_x                                  |numeric   |Horizontal position of the pitch crossing the plate (feet from center). |
#'    |plate_z                                  |numeric   |Vertical position of the pitch crossing the plate (feet above ground). |
#'    |on_3b                                    |integer   |MLBAM ID of the runner on third base, if any; published as a float and cast to Int64 by the loader. |
#'    |on_2b                                    |integer   |MLBAM ID of the runner on second base, if any; published as a float and cast to Int64 by the loader. |
#'    |on_1b                                    |integer   |MLBAM ID of the runner on first base, if any; published as a float and cast to Int64 by the loader. |
#'    |outs_when_up                             |integer   |Number of outs when the batter came to the plate. |
#'    |inning                                   |integer   |Inning number. |
#'    |inning_topbot                            |character |Half of the inning (Top or Bot). |
#'    |hc_x                                     |numeric   |Hit coordinate X on the field diagram. |
#'    |hc_y                                     |numeric   |Hit coordinate Y on the field diagram. |
#'    |tfs_deprecated                           |numeric   |Deprecated time-from-start field, no longer populated. |
#'    |tfs_zulu_deprecated                      |numeric   |Deprecated Zulu time-from-start field, no longer populated. |
#'    |umpire                                   |numeric   |Deprecated umpire field; always null. |
#'    |sv_id                                    |character |Deprecated Sportvision/Statcast pitch identifier, no longer populated. |
#'    |vx0                                      |numeric   |Velocity of the pitch in the x-direction at y=50 ft (ft/s). |
#'    |vy0                                      |numeric   |Velocity of the pitch in the y-direction at y=50 ft (ft/s). |
#'    |vz0                                      |numeric   |Velocity of the pitch in the z-direction at y=50 ft (ft/s). |
#'    |ax                                       |numeric   |Acceleration of the pitch in the x-direction at y=50 ft (ft/s^2). |
#'    |ay                                       |numeric   |Acceleration of the pitch in the y-direction at y=50 ft (ft/s^2). |
#'    |az                                       |numeric   |Acceleration of the pitch in the z-direction at y=50 ft (ft/s^2). |
#'    |sz_top                                   |numeric   |Top of the batter's strike zone for the pitch (feet). |
#'    |sz_bot                                   |numeric   |Bottom of the batter's strike zone for the pitch (feet). |
#'    |hit_distance_sc                          |numeric   |Statcast-measured projected distance of the batted ball (feet). |
#'    |launch_speed                             |numeric   |Exit velocity of the batted ball (mph). |
#'    |launch_angle                             |numeric   |Vertical launch angle of the batted ball (degrees). |
#'    |effective_speed                          |numeric   |Perceived velocity adjusted for release extension (mph). |
#'    |release_spin_rate                        |numeric   |Spin rate of the pitch at release (rpm). |
#'    |release_extension                        |numeric   |Distance toward the plate at release (feet). |
#'    |game_pk                                  |integer   |Unique MLB game identifier. |
#'    |fielder_2                                |integer   |MLBAM ID of the catcher. |
#'    |fielder_3                                |integer   |MLBAM ID of the first baseman. |
#'    |fielder_4                                |integer   |MLBAM ID of the second baseman. |
#'    |fielder_5                                |integer   |MLBAM ID of the third baseman. |
#'    |fielder_6                                |integer   |MLBAM ID of the shortstop. |
#'    |fielder_7                                |integer   |MLBAM ID of the left fielder. |
#'    |fielder_8                                |integer   |MLBAM ID of the center fielder. |
#'    |fielder_9                                |integer   |MLBAM ID of the right fielder. |
#'    |release_pos_y                            |numeric   |Release position of the ball toward the plate (feet). |
#'    |estimated_ba_using_speedangle            |numeric   |Expected batting average based on exit velocity and launch angle. |
#'    |estimated_woba_using_speedangle          |numeric   |Expected wOBA based on exit velocity and launch angle. |
#'    |woba_value                               |numeric   |wOBA value assigned to the event. |
#'    |woba_denom                               |numeric   |wOBA denominator (plate-appearance weight) for the event. |
#'    |babip_value                              |numeric   |BABIP value assigned to the event (0 or 1). |
#'    |iso_value                                |numeric   |Isolated power value assigned to the event. |
#'    |launch_speed_angle                       |numeric   |Batted-ball classification code (1-6) from exit velocity and angle. |
#'    |at_bat_number                            |integer   |Sequential plate-appearance number within the game. |
#'    |pitch_number                             |integer   |Pitch number within the plate appearance. |
#'    |pitch_name                               |character |Full name of the pitch type (e.g. 4-Seam Fastball, Slider). |
#'    |home_score                               |integer   |Home team score before the pitch (see post_home_score). |
#'    |away_score                               |integer   |Away team score before the pitch (see post_away_score). |
#'    |bat_score                                |integer   |Batting team score before the pitch. |
#'    |fld_score                                |integer   |Fielding team score before the pitch. |
#'    |post_away_score                          |integer   |Away team score after the pitch. |
#'    |post_home_score                          |integer   |Home team score after the pitch. |
#'    |post_bat_score                           |integer   |Batting team score after the pitch. |
#'    |post_fld_score                           |integer   |Fielding team score after the pitch. |
#'    |if_fielding_alignment                    |character |Infield defensive alignment (Standard, Strategic, Infield shift). |
#'    |of_fielding_alignment                    |character |Outfield defensive alignment (Standard, Strategic, 4th outfielder). |
#'    |spin_axis                                |numeric   |Spin axis of the pitch as a clock-face angle (degrees). |
#'    |delta_home_win_exp                       |numeric   |Change in home team win expectancy on the play. |
#'    |delta_run_exp                            |numeric   |Change in run expectancy on the play. |
#'    |bat_speed                                |numeric   |Bat speed at the point of contact (mph). |
#'    |swing_length                             |numeric   |Length of the swing path to contact (feet). |
#'    |miss_distance                            |numeric   |How far the bat missed the ball on a swing and miss (Savant bat tracking); null on every other pitch and before bat tracking. |
#'    |estimated_slg_using_speedangle           |numeric   |Expected slugging based on exit velocity and launch angle. |
#'    |delta_pitcher_run_exp                    |numeric   |Change in run expectancy credited to the pitcher. |
#'    |hyper_speed                              |numeric   |Adjusted (90th-percentile) exit velocity (mph). |
#'    |home_score_diff                          |integer   |Home team score minus away team score before the pitch. |
#'    |bat_score_diff                           |integer   |Batting team score minus fielding team score before the pitch. |
#'    |home_win_exp                             |numeric   |Home team win expectancy before the play. |
#'    |bat_win_exp                              |numeric   |Batting team win expectancy before the play. |
#'    |age_pit_legacy                           |integer   |Pitcher age using the legacy calculation. |
#'    |age_bat_legacy                           |integer   |Batter age using the legacy calculation. |
#'    |age_pit                                  |integer   |Pitcher age for the season. |
#'    |age_bat                                  |integer   |Batter age for the season. |
#'    |n_thruorder_pitcher                      |integer   |Times through the order the pitcher is facing the lineup. |
#'    |n_priorpa_thisgame_player_at_bat         |integer   |Number of prior plate appearances by the batter in the game. |
#'    |pitcher_days_since_prev_game             |numeric   |Days since the pitcher's previous game appearance. |
#'    |batter_days_since_prev_game              |numeric   |Days since the batter's previous game appearance. |
#'    |pitcher_days_until_next_game             |numeric   |Days until the pitcher's next game appearance. |
#'    |batter_days_until_next_game              |numeric   |Days until the batter's next game appearance. |
#'    |api_break_z_with_gravity                 |numeric   |Vertical pitch break including gravity (inches). |
#'    |api_break_x_arm                          |numeric   |Horizontal pitch break to the pitcher's arm side (inches). |
#'    |api_break_x_batter_in                    |numeric   |Horizontal pitch break toward/away from the batter (inches). |
#'    |arm_angle                                |numeric   |Pitcher's arm angle at release (degrees). |
#'    |attack_angle                             |numeric   |Angle of the bat's path at contact (degrees). |
#'    |attack_direction                         |numeric   |Horizontal direction of the swing at contact (degrees). |
#'    |swing_path_tilt                          |numeric   |Vertical tilt of the swing path (degrees). |
#'    |intercept_ball_minus_batter_pos_x_inches |numeric   |Horizontal offset of ball-bat intercept from batter position (inches). |
#'    |intercept_ball_minus_batter_pos_y_inches |numeric   |Depth offset of ball-bat intercept from batter position (inches). |
#'    |season                                   |integer   |Season (calendar year). |
#'
#' @export
#' @examples
#' \donttest{
#'   try(load_mlb_statcast(2020))
#' }
load_mlb_statcast <- function(seasons = most_recent_mlb_season(), ...,
                              dbConnection = NULL, tablename = NULL) {
  rlang::check_dots_empty()
  .mlb_model_release_loader(seasons, "mlb_statcast", "mlb_statcast", 2015,
    "MLB Statcast pitches from the SportsDataverse data repo",
    dbConnection = dbConnection, tablename = tablename,
    transform = .statcast_runner_ids_integer)
}

# The release stores the runner ids as doubles; ids join as integers
# elsewhere (mlb_pbp, the Stats API), so pin them here.
#' @keywords internal
#' @noRd
.statcast_runner_ids_integer <- function(out) {
  for (col in intersect(c("on_1b", "on_2b", "on_3b"), names(out))) {
    data.table::set(out, j = col, value = as.integer(out[[col]]))
  }
  out
}
