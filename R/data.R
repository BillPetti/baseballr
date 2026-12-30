#' @name column_structure_draft_mlb
#' @title  **Column structure of the MLB Draft data**
#' @description A tibble giving column structure of MLB Draft data
#' @docType data
#' @keywords datasets
"column_structure_draft_mlb"

#' @name stats_api_live_empty_df
#' @title **Column structure of MLB Stats Live Game API data frame**
#' @description An empty tibble 
#' @docType data
#' @keywords datasets
"stats_api_live_empty_df"

#' @name teams_lu_table
#' @title  **A Team Lookup Table**
#' @description A Team Lookup Table
#' @docType data
#' @keywords datasets
"teams_lu_table"

#' @title **Statcast Label Imputation**
#' @description The launch speed and angle Statcast gave balls in play it did not
#' track from 2015 to 2019, by batted ball type and result. The first 44 rows
#' date from the first version of this table; the others are the values Baseball
#' Savant served in December 2026, with angles in whole degrees. Used by
#' [label_statcast_imputed_data()].
#' @format A data frame with 4 columns:
#'
#'  |col_name |types     |description                                      |
#'  |:--------|:---------|:------------------------------------------------|
#'  |ila      |integer   |Launch angle in degrees, times 10,000.           |
#'  |ils      |integer   |Launch speed in miles per hour, times 10,000.    |
#'  |bb_type  |character |Batted ball type, as in [statcast_search()].     |
#'  |events   |character |Result of the plate appearance, as in [statcast_search()]. |
#' @name statcast_impute
#' @docType data
#' @keywords datasets
"statcast_impute"
