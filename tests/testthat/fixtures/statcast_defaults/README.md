# Balls in play with default launch values

`balls_in_play.csv`: every ball in play of five games, as Baseball Savant served them in December 2026: 414853 and 414868
(2015), 490665 (2017), 565145 (2019) and 634491 (2021). From the saved Savant files of `sportsdataverse/baseballr-mlb-raw`
(`mlb/raw/savant/{season}/{game_pk}.csv.gz`, rows with `type` "X"), cut to the columns the label reads.

The first four are games in which many balls were not tracked: 26, 34, 17 and 14 of their balls in play have one of
Statcast's default speed and angle pairs. The 2021 game has one ball at such a pair, 98.8 mph and 17 degrees (a double), by chance.
