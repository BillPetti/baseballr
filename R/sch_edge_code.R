#' @title **Edge Code**
#'
#' @description This function allows you to classify individual pitches based on the various categories from the Edge% metric. The dataframe passed to the function must include the batter's handedness, the px and pz coordinates from the PITCHf/x system (or Statcast's plate_x and plate_z, which are used when px / pz are absent), and the batter's height.
#' @param df A dataframe that, at a minimum, includes the following columns: batter height (b_height), the batter's handedness (stand), vertical location of the pitch (pz), and then horizontal location of the pitch (pz)
#' @param height_var_name The name of the variable in the data set that includes the batter's height. Defaults to b_height, which holds feet and inches as text: `"6-2"`, or `"6' 2\""` as [mlb_people()] returns it. If the variable name is "Height" it assumes the variable is already converted to inches (as is the case in some databases)
#' @return Returns a tibble with the additional edge columns necessary for calculations. 
#' @importFrom dplyr filter bind_rows
#' @export

edge_code <- function(df, height_var_name = "b_height") {

  # Statcast (Baseball Savant) data names these plate_x / plate_z / description;
  # map them onto the PITCHf/x names when the PITCHf/x columns are absent.
  if (is.null(df[["px"]]) && !is.null(df[["plate_x"]])) df$px <- df$plate_x
  if (is.null(df[["pz"]]) && !is.null(df[["plate_z"]])) df$pz <- df$plate_z
  if (is.null(df[["des2"]]) && !is.null(df[["description"]])) {
    df$des2 <- sub("hit into play", "in play", gsub("_", " ", df$description))
  }

  if (height_var_name == "b_height") {
    if (is.factor(df$px)) {df$px <- as.numeric(levels(df$px))[df$px]}
    if (is.factor(df$pz)) {df$pz <- as.numeric(levels(df$pz))[df$pz]}
    df$b_height_inch <- .height_to_inches(df$b_height)
    df$called_pitch <- ifelse(grepl("Called|Ball", df$des2, ignore.case = TRUE), 1, 0)
    df$called_strike <- ifelse(grepl("Called", df$des2, ignore.case = TRUE), 1, 0)
    df$swing <- ifelse(grepl("Swinging|Foul|In play", df$des2, ignore.case = TRUE), 1, 0)
    df$whiff <- ifelse(grepl("Swinging", df$des2, ignore.case = TRUE), 1, 0)
    LHH <- df |> dplyr::filter(.data$stand == "L")
    RHH <- df |> dplyr::filter(.data$stand == "R")
    LHH$location <- with(LHH, ifelse(!is.na(px) & !is.na(pz) & px > .21 & px < .81 & pz > (.35 + b_height_inch/12 *.229) & pz < (2.0 + b_height_inch/12 *.229), "Inside Edge", ifelse(!is.na(px) & !is.na(pz) & px > -1.20 & px < -0.9 & pz > (.35 + b_height_inch/12 *.229) & pz < (2.0 + b_height_inch/12 *.229), "Outside Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -0.9 & px <= .21 & pz > (1.7 + b_height_inch/12 *.229) & pz < (2.0 + b_height_inch/12 *.229), "Upper Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -0.9 & px <= .21 & pz > (.35 + b_height_inch/12 *.229) & pz < (.65 + b_height_inch/12 *.229), "Lower Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -0.9 & px <= .21 & pz >= (.65 + b_height_inch/12 *.229) & pz <= (1.7 + b_height_inch/12 *.229), "Heart", ifelse(is.na(px) | is.na(pz), NA, "Out of Zone")))))))
    RHH$location <- with(RHH, ifelse(!is.na(px) & !is.na(pz) & px > -1.03 & px < -.43 & pz > (.92 + b_height_inch/12 *.136) & pz < (2.6 + b_height_inch/12 *.136), "Inside Edge", ifelse(!is.na(px) & !is.na(pz) & px > .7 & px < 1.00 & pz > (.92 + b_height_inch/12 *.136) & pz < (2.6 + b_height_inch/12 *.136), "Outside Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -.43 & px <= .70 & pz > (2.3 + b_height_inch/12 *.136) & pz < (2.6 + b_height_inch/12 *.136), "Upper Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -.43 & px <= .70 & pz > (.92 + b_height_inch/12 *.136) & pz < (1.22 + b_height_inch/12 *.136), "Lower Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -.43 & px <= .70 & pz >= (1.22 + b_height_inch/12 *.136) & pz <= (2.30 + b_height_inch/12 *.136), "Heart", ifelse(is.na(px) | is.na(pz), NA, "Out of Zone")))))))
    df_combined <- dplyr::bind_rows(LHH, RHH)
    df_combined$Upper_Edge <- with(df_combined, ifelse(location == "Upper Edge", 1, 0))
    df_combined$Lower_Edge <- with(df_combined, ifelse(location == "Lower Edge", 1, 0))
    df_combined$Inside_Edge <- with(df_combined, ifelse(location == "Inside Edge", 1, 0))
    df_combined$Outside_Edge <- with(df_combined, ifelse(location == "Outside Edge", 1, 0))
    df_combined$Heart <- with(df_combined, ifelse(location == "Heart", 1, 0))
    df_combined$OutOfZone <- with(df_combined, ifelse(location == "Out of Zone", 1, 0))
    return(df_combined)
    
  } else {
    
    if (is.factor(df$px)) {df$px <- as.numeric(levels(df$px))[df$px]}
    if (is.factor(df$pz)) {df$pz <- as.numeric(levels(df$pz))[df$pz]}
    df$b_height_inch <- df$Height
    df$called_pitch <- ifelse(grepl("Called|Ball",
                                    df$description,
                                    ignore.case = TRUE), 1, 0)
    df$called_strike <- ifelse(grepl("Called", df$description,
                                     ignore.case = TRUE), 1, 0)
    df$swing <- ifelse(grepl("Swinging|Foul|In play", df$description,
                             ignore.case = TRUE), 1, 0)
    df$whiff <- ifelse(grepl("Swinging", df$description,
                             ignore.case = TRUE), 1, 0)
    LHH <- df |> 
      dplyr::filter(.data$stand == "L")
    RHH <- df |> 
      dplyr::filter(.data$stand == "R")
    LHH$location <- with(LHH, ifelse(!is.na(px) & !is.na(pz) & px > .21 & 
                                       px < .81 & pz > (.35 + b_height_inch/12 *.229) & 
                                       pz < (2.0 + b_height_inch/12 *.229), 
                                     "Inside Edge", 
                                     ifelse(!is.na(px) & !is.na(pz) & px > -1.20 & 
                                              px < -0.9 & pz > (.35 + b_height_inch/12 *.229) 
                                            & pz < (2.0 + b_height_inch/12 *.229), 
                                            "Outside Edge", 
                                            ifelse(!is.na(px) & !is.na(pz) & px >= -0.9 & px <= .21 & pz > (1.7 + b_height_inch/12 *.229) & pz < (2.0 + b_height_inch/12 *.229), "Upper Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -0.9 & px <= .21 & pz > (.35 + b_height_inch/12 *.229) & pz < (.65 + b_height_inch/12 *.229), "Lower Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -0.9 & px <= .21 & pz >= (.65 + b_height_inch/12 *.229) & pz <= (1.7 + b_height_inch/12 *.229), "Heart", ifelse(is.na(px) | is.na(pz), NA, "Out of Zone")))))))
    RHH$location <- with(RHH, ifelse(!is.na(px) & !is.na(pz) & px > -1.03 & px < -.43 & pz > (.92 + b_height_inch/12 *.136) & pz < (2.6 + b_height_inch/12 *.136), "Inside Edge", ifelse(!is.na(px) & !is.na(pz) & px > .7 & px < 1.00 & pz > (.92 + b_height_inch/12 *.136) & pz < (2.6 + b_height_inch/12 *.136), "Outside Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -.43 & px <= .70 & pz > (2.3 + b_height_inch/12 *.136) & pz < (2.6 + b_height_inch/12 *.136), "Upper Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -.43 & px <= .70 & pz > (.92 + b_height_inch/12 *.136) & pz < (1.22 + b_height_inch/12 *.136), "Lower Edge", ifelse(!is.na(px) & !is.na(pz) & px >= -.43 & px <= .70 & pz >= (1.22 + b_height_inch/12 *.136) & pz <= (2.30 + b_height_inch/12 *.136), "Heart", ifelse(is.na(px) | is.na(pz), NA, "Out of Zone")))))))
    df_combined <- dplyr::bind_rows(LHH, RHH)
    df_combined$Upper_Edge <- with(df_combined, ifelse(location == "Upper Edge", 1, 0))
    df_combined$Lower_Edge <- with(df_combined, ifelse(location == "Lower Edge", 1, 0))
    df_combined$Inside_Edge <- with(df_combined, ifelse(location == "Inside Edge", 1, 0))
    df_combined$Outside_Edge <- with(df_combined, ifelse(location == "Outside Edge", 1, 0))
    df_combined$Heart <- with(df_combined, ifelse(location == "Heart", 1, 0))
    df_combined$OutOfZone <- with(df_combined, ifelse(location == "Out of Zone", 1, 0))
    return(df_combined)
  }
}

# Feet and inches as text ("6-2", "6' 2\"") to inches. A height that is not in
# either form is NA, with a warning: every edge depends on the height.
#' @keywords internal
#' @noRd
.height_to_inches <- function(height) {
  height <- as.character(height)
  pattern <- "^\\s*([0-9]+)\\s*[-']\\s*([0-9]+(\\.[0-9]+)?)\\s*\"?\\s*$"
  ok <- grepl(pattern, height)
  bad <- unique(height[!ok & !is.na(height)])
  if (length(bad) > 0L) {
    cli::cli_warn("{.arg b_height} must be feet and inches, such as {.val 6-2}: can't read {.val {bad}}.")
  }
  inches <- rep(NA_real_, length(height))
  inches[ok] <- as.numeric(sub(pattern, "\\1", height[ok])) * 12 +
    as.numeric(sub(pattern, "\\2", height[ok]))
  inches
}
