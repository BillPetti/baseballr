# Run from the package root. statcast_impute.csv holds the launch speed and angle (times 10,000) Statcast gave balls in
# play it did not track, by batted ball type and result.
#
# Rows 1-44 are the table's first version. Rows 45-65 were read from Baseball Savant's files as served in December 2026
# (all 633,795 balls in play of 2015-2019 with a launch speed): a speed and angle pair is a default for a type and result when it
# comes up more than 6 times as often, plus 6, as the pairs within 1 mph and 2 degrees of it do. Such pairs hold 55,545
# balls in play of those seasons; by the counts around them, about 95 of those are chance. None stands out from 2020 on.
statcast_impute <- utils::read.csv("data-raw/statcast_impute.csv")
stopifnot(!anyDuplicated(statcast_impute))

usethis::use_data(statcast_impute, overwrite = TRUE)
