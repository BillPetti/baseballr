# Using Statcast Pitch Data

In this example, the `baseballr` package is used to acquire Statcast
data for Corbin Burnes for the 2021 season.

This data is then used to generate different plots to showcase his
arsenal and his cutter’s velocity by inning.

## Load Packages

``` r

library(baseballr)
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
library(ggplot2)
# team logos and colors: install.packages("sdvplotR")
library(sdvplotR)
```

## Find Corbin Burnes’ MLBAM ID

``` r

burnes_id <- baseballr::playerid_lookup(last_name = "Burnes", first_name = "Corbin") %>% 
  dplyr::pull(mlbam_id)
```

## Use Burnes’ ID To Load Statcast Data

``` r

burnes_data <- baseballr::statcast_search_pitchers(start_date = "2021-03-01",
                                                   end_date = "2021-12-01",
                                                   pitcherid = burnes_id)
```

This block will download all of Corbin Burnes’ pitches from March 1st
through December 1st.

## Clean Data

If this is your first time looking at Statcast data I recommend looking
at their [documentation](https://baseballsavant.mlb.com/csv-docs) for
for the dataset returned. It’ll walk you through the data represented by
each column and give you a better idea of the data points collected for
each pitch.

Some of the more common data points used for pitching analysis:

- `pitcher` : Pitcher’s MLBAM ID
- `pitch_name`/`pitch_type` : Pitch Name/Type
- `release_speed` : Velocity
- `pfx_z`/`pfx_x` : Pitch Movement
- `release_spin_rate` : Spin Rate
- `spin_axis` : Spin Axis
- `release_pos_x`/`release_pos_y`/`release_pos_z` : Release position
- `release_extension` : Extension, how far in front of the pitching
  rubber the ball is released (feet)
- `plate_z`/`plate_x` : Pitch Location

Since we’re going to be making a scatterplot of Corbin Burnes’ pitch
movement, we need to make sure we have the data in the proper format to
match a traditional movement plot. The `pfx_x` and `pfx_z` columns are
both in feet so let’s create two new columns and convert them to inches.
`pfx_x` is also from the catcher’s point of view so let’s also reverse
it to be from the pitcher’s.

``` r

# The glimpse function is something I use regularly
# to quickly preview the data I'm working with.
# Try it out if you haven't used it before!
# 
# 
# burnes_data %>% dplyr::glimpse()

burnes_cleaned_data <- burnes_data %>% 
  # Only keep rows with pitch movement readings
  # and during the regular season
  dplyr::filter(!is.na(pfx_x), !is.na(pfx_z),
                game_type == "R") %>% 
  dplyr::mutate(pfx_x_in_pv = -12*pfx_x,
                pfx_z_in = 12*pfx_z)
  
```

## Create A Movement Plot

Now that we’ve created our new columns, let’s use them to plot how
Corbin Burnes’ pitches move.
[`sdvplotR::geom_sdv_logos()`](https://sdvplotR.sportsdataverse.org/reference/geom_sdv_logos.html)
puts the logo of his 2021 team, the Brewers, in the corner of the chart.

``` r

# Make a named vector to scale pitch colors with
pitch_colors <- c("4-Seam Fastball" = "red",
                  "2-Seam Fastball" = "blue",
                  "Sinker" = "cyan",
                  "Cutter" = "violet",
                  "Fastball" = "black",
                  "Curveball" = "green",
                  "Knuckle Curve" = "pink",
                  "Slider" = "orange",
                  "Changeup" = "gray50",
                  "Split-Finger" = "beige",
                  "Knuckleball" = "gold")

# Find unique pitch types to not have unnecessary pitches in legend
burnes_pitch_types <- unique(burnes_cleaned_data$pitch_name)

burnes_cleaned_data %>% 
  ggplot2::ggplot(ggplot2::aes(x = pfx_x_in_pv, y = pfx_z_in, color = pitch_name)) +
  ggplot2::geom_vline(xintercept = 0) +
  ggplot2::geom_hline(yintercept = 0) +
  # Make the points slightly transparent
  ggplot2::geom_point(size = 1.5, alpha = 0.25) +
  # inherit.aes = FALSE: an image that inherits `color` is painted over with it
  sdvplotR::geom_sdv_logos(ggplot2::aes(x = x, y = y, team = team),
                           data = data.frame(x = -20.5, y = 21.5, team = "MIL"),
                           league = "mlb", height = 0.15, inherit.aes = FALSE) +
  # Scale the pitch colors to match what we defined above
  # and limit it to only the pitches Burnes throws
  ggplot2::scale_color_manual(values = pitch_colors,
                              limits = burnes_pitch_types) +
  # Scale axes and add " to end of labels to denote inches
  ggplot2::scale_x_continuous(limits = c(-25,25),
                              breaks = seq(-20,20, 5),
                              labels = scales::number_format(suffix = "\"")) +
  ggplot2::scale_y_continuous(limits = c(-25,25),
                              breaks = seq(-20,20, 5),
                              labels = scales::number_format(suffix = "\"")) +
  ggplot2::coord_equal() +
  ggplot2::labs(title = "Corbin Burnes Pitch Movement",
                subtitle = "2021 MLB Season | Pitcher's POV",
                caption = "Data: Baseball Savant via baseballr", 
                x = "Horizontal Break",
                y = "Induced Vertical Break",
                color = "Pitch Name")
```

![](using_statcast_pitch_data_files/figure-html/movement-plot-1.png)

I like to use `pitch_name` to color my scatterplots as it gives the full
pitch name in the legend, but `pitch_type` would also work if you prefer
the shorter abbreviations (ex: 4-Seam Fastball = FF). If you were to use
`pitch_type` instead, be sure to make a new vector for the colors.

## Count Tracked Pitches Per Game

For a workload summary, count pitches from the original query result
before filtering out missing movement measurements. A pitch can be
present in the export even when its movement measurements are missing.
Use `game_pk` to keep the games of a doubleheader separate.

``` r

burnes_pitch_counts <- burnes_data |>
  dplyr::filter(game_type == "R", !is.na(game_pk), !is.na(pitch_type)) |>
  dplyr::distinct(game_pk, at_bat_number, pitch_number) |>
  dplyr::count(game_pk, name = "tracked_pitches")

head(burnes_pitch_counts)
#> ── MLB Baseball Savant Statcast Search data from baseballsavant.mlb.com
#> ℹ Data updated: 2026-12-30 07:00:03 UTC
#> # A tibble: 6 × 2
#>   game_pk tracked_pitches
#>     <dbl>           <int>
#> 1  632260              42
#> 2  632346             104
#> 3  632425             101
#> 4  632533             115
#> 5  632610              86
#> 6  632687              93
```

This counts classified pitch records in the Statcast export. If you need
an official pitch count, compare it with the game box score.

## Velo By Inning

Now let’s take a look at Corbin Burnes’ pitch velo by inning for his
trademark cutter.

``` r


burnes_velo_by_inning <- burnes_cleaned_data %>% 
  dplyr::filter(pitch_name == "Cutter") %>% 
  dplyr::group_by(inning, pitch_name) %>% 
  dplyr::summarize(average_velo = mean(release_speed, na.rm = TRUE))
#> `summarise()` has regrouped the output.
#> ℹ Summaries were computed grouped by inning and pitch_name.
#> ℹ Output is grouped by inning.
#> ℹ Use `summarise(.groups = "drop_last")` to silence this message.
#> ℹ Use `summarise(.by = c(inning, pitch_name))` for per-operation
#>   grouping (`?dplyr::dplyr_by`) instead.

burnes_velo_by_inning %>% 
  ggplot2::ggplot(ggplot2::aes(x = inning, y = average_velo)) +
  # drawn in the colors of his 2021 team, the Brewers
  ggplot2::geom_line(linewidth = 1.5, color = sdvplotR::sdv_team_colors("mlb", "MIL", "secondary")) +
  ggplot2::geom_point(size = 3, color = sdvplotR::sdv_team_colors("mlb", "MIL")) +
  ggplot2::scale_x_continuous(breaks = 1:9) +
  ggplot2::scale_y_continuous(limits = c(90, 100)) +
  ggplot2::labs(title = "Corbin Burnes Cutter Velo By Inning",
                subtitle = "2021 MLB Season",
                caption = "Data: Baseball Savant via baseballr",
                x = "Inning",
                y = "Average Velo")
```

![](using_statcast_pitch_data_files/figure-html/velo-by-inning-1.png)

## Conclusion

These were just two examples of things you can do with pitch data
acquired using baseballr. Statcast data goes back to 2015 and contains a
multitude of data points for each pitch/batted ball event so there’s
endless things to go research!

## Beyond MLB: minors and the World Baseball Classic

Baseball Savant serves minor-league and World Baseball Classic Statcast
data from separate search routes, so those games never appear in
[`statcast_search()`](https://billpetti.github.io/baseballr/reference/statcast_search.md)
results. The package wraps them with the same interface and columns:

``` r

# Triple-A pitch data (Statcast tracking in MiLB parks began 2023)
milb <- statcast_search_minors(start_date = "2024-06-01", end_date = "2024-06-01")

# World Baseball Classic
wbc <- statcast_search_wbc(start_date = "2023-03-21", end_date = "2023-03-21")
```

## **Our Authors**

- [Bill Petti](https://x.com/BillPetti)
  [![@BillPetti](https://img.shields.io/twitter/follow/BillPetti?color=blue&label=%40BillPetti&logo=x&style=for-the-badge)](https://x.com/BillPetti)
  [![@BillPetti](https://img.shields.io/github/followers/BillPetti?color=eee&logo=Github&style=for-the-badge)](https://github.com/BillPetti)
- [Saiem Gilani](https://x.com/saiemgilani)
  [![@saiemgilani](https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge)](https://x.com/saiemgilani)
  [![@saiemgilani](https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge)](https://github.com/saiemgilani)

### **Our Contributors**

- [Ben Baumer](https://x.com/BaumerBen)
  [![@BaumerBen](https://img.shields.io/twitter/follow/BaumerBen?color=blue&label=%40BaumerBen&logo=x&style=for-the-badge)](https://x.com/BaumerBen)
  [![@beanumber](https://img.shields.io/github/followers/beanumber?color=eee&logo=Github&style=for-the-badge)](https://github.com/beanumber)
- [Ben Dilday](https://x.com/BenDilday)
  [![@BenDilday](https://img.shields.io/twitter/follow/BenDilday?color=blue&label=%40BenDilday&logo=x&style=for-the-badge)](https://x.com/BenDilday)
  [![@bdilday](https://img.shields.io/github/followers/bdilday?color=eee&logo=Github&style=for-the-badge)](https://github.com/bdilday)
- [Robert Frey](https://x.com/RobertFrey40)
  [![@RobertFrey40](https://img.shields.io/twitter/follow/RobertFrey40?color=blue&label=%40RobertFrey40&logo=x&style=for-the-badge)](https://x.com/RobertFrey40)
  [![@robert-frey](https://img.shields.io/github/followers/robert-frey?color=eee&logo=Github&style=for-the-badge)](https://github.com/robert-frey)
- [Camden Kay](https://x.com/k_camden)
  [![@k_camden](https://img.shields.io/twitter/follow/k_camden?color=blue&label=%40k_camden&logo=x&style=for-the-badge)](https://x.com/k_camden)
  [![@camdenk](https://img.shields.io/github/followers/camdenk?color=eee&logo=Github&style=for-the-badge)](https://github.com/camdenk)

### **Citation**

To cite the [**`baseballr`**](https://baseballr.sportsdataverse.org/) R
package in publications, use:

BibTeX Citation

``` bibtex
@misc{baseballr,
  author = {Bill Petti and Saiem Gilani},
  title = {baseballr: An R Package for Baseball Data Acquisition and Analysis},
  url = {https://baseballr.sportsdataverse.org/},
  year = {2026}
}
```

### **Related SportsDataverse packages**

- [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) - college
  football
- [**hoopR**](https://hoopR.sportsdataverse.org/) - men’s basketball
- [**wehoop**](https://wehoop.sportsdataverse.org/) - women’s basketball
- [**baseballr**](https://baseballr.sportsdataverse.org/) - baseball
- [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) - hockey
- [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) - betting odds
- [**sportyR**](https://sportyR.sportsdataverse.org/) - playing surfaces
- [**sportsdataverse-py**](https://py.sportsdataverse.org/) - the Python
  package
- [**sportsdataverse-R**](https://r.sportsdataverse.org/) - the R
  meta-package
