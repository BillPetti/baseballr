# **Statcast Label Imputation**

The launch speed and angle Statcast gave balls in play it did not track
from 2015 to 2019, by batted ball type and result. The first 44 rows
date from the first version of this table; the others are the values
Baseball Savant served in December 2026, with angles in whole degrees.
Used by
[`label_statcast_imputed_data()`](https://billpetti.github.io/baseballr/reference/label_statcast_imputed_data.md).

## Usage

``` r
statcast_impute
```

## Format

A data frame with 4 columns:

|  |  |  |
|----|----|----|
| col_name | types | description |
| ila | integer | Launch angle in degrees, times 10,000. |
| ils | integer | Launch speed in miles per hour, times 10,000. |
| bb_type | character | Batted ball type, as in [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md). |
| events | character | Result of the plate appearance, as in [`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md). |
