######################### GLOBAL LOCALITY PROFILES CODE ########################

# Contains various settings and functions to be used in other locality profile scripts

# How to use this script:
# source("helper_scripts/global_script.R)

## Packages for functions ----
# (** note - should this contain all packages necessary for locality profiles?
# and automatically installing missing packages?)
library(data.table)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(ggrepel)
library(ggmap)
library(sf)
library(stringr)
library(forcats)
library(purrr)
library(janitor)
library(glue)
library(fs)
library(arrow)
library(phsstyles)
library(scales)
library(flextable)
library(officer)
library(memoise)
library(phsmethods)

# Prefer dplyr functions if there's a conflict
conflicted::conflict_prefer_all("dplyr", quiet = TRUE)

lp_path <- "/conf/LIST_analytics/West Hub/02 - Scaled Up Work/RMarkdown/Locality Profiles/"

#### Colours & Formatting #### ----

## PHS colour palette from phsstyles
palette <- phsstyles::phs_colours(c(
  "phs-purple",
  "phs-magenta",
  "phs-blue",
  "phs-green",
  "phs-graphite",
  "phs-teal",
  "phs-liberty",
  "phs-rust"
))


## Function for formatting a value for R Markdown text
# First determines how many dps the value should have
# Then adds a comma for numbers over 1000 (becomes "1,000")

format_number_for_text <- function(x) {
  x <- ifelse(
    abs(x) < 1,
    round_half_up(x, 2), # if x < 1 then show 2dp
    ifelse(
      abs(x) < 100,
      round_half_up(x, 1), # if 1 =< x < 100 then 1dp
      round_half_up(x)
    )
  ) # if 10 =< x then no decimal places

  format(x, big.mark = ",")
}

# This will return the correct article depending on the (max 2-digit) number supplied
# e.g.
# 81.2 -> an
# 18 -> an
# 7.2 -> an
# To be used for "a xx increase" which could be "an xx increase"
get_article <- function(number) {
  # Cast as a character, so we are sure of the type
  number_chr <- as.character(number)

  if (identical(number_chr, character(0))) {
    # If the number wasn't calculated we still need to deal with it.
    return("-")
  }

  if (startsWith(number_chr, "8") || startsWith(number_chr, "18")) {
    return("an")
  } else {
    return("a")
  }
}

## Theme for charts ----
# This theme is similar to theme_phs() from phsstyles but adapted to locality profiles
# Differences include smaller text (to ensure names of areas always fit regardless of length)
# Code taken from phsstyles Github page
# https://github.com/Public-Health-Scotland/phsstyles/blob/master/R/theme_phs.R

theme_profiles <- function() {
  fontStyle <- "sans"
  gridLineColor <- grDevices::rgb(190 / 255, 190 / 255, 190 / 255)
  fontSize <- 11

  ggplot2::theme(
    # Text format:
    # This sets the font, size, type and colour of text for the chart's title
    plot.title = ggplot2::element_text(
      family = fontStyle,
      size = fontSize,
      face = "bold"
    ),

    # Legend format
    # This sets the position and alignment of the legend, removes a title and
    # background for it and sets the requirements for any text within the legend.
    # The legend may often need some more manual tweaking when it comes to its
    # exact position based on the plot coordinates.
    legend.position = "bottom",
    legend.background = ggplot2::element_blank(),
    legend.title = ggplot2::element_blank(),
    legend.key = ggplot2::element_blank(),
    legend.text = ggplot2::element_text(
      family = fontStyle,
      size = fontSize,
      hjust = 0 # Replaces legend.text.align = 0
    ),

    # Axis format
    # This sets the text font, size and colour for the axis test, as well as
    # setting the margins and removes lines and ticks.
    # In some cases, axis lines and axis ticks are things we would want to have
    # in the chart - the cookbook shows examples of how to do so.
    axis.title = ggplot2::element_text(
      family = fontStyle,
      size = fontSize
    ),
    axis.text = ggplot2::element_text(
      family = fontStyle,
      size = fontSize
    ),
    axis.ticks = ggplot2::element_blank(),
    axis.line = ggplot2::element_blank(),

    # Grid Lines
    # This removes all minor gridlines and adds major vertical gridlines.
    # In many cases you will want to change this to remove vertical gridlines
    # and add horizontal gridlines. The cookbook shows you examples for doing so
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major.x = ggplot2::element_line(color = gridLineColor),
    panel.grid.major.y = ggplot2::element_blank(),

    # Blank Background
    # This sets the panel background as blank, removing the standard grey ggplot
    # background colour from the plot
    panel.background = ggplot2::element_blank()
  )
}

# Map background
get_basemap_raw <- function(
  min_long,
  min_lat,
  max_long,
  max_lat,
  stadia_maps_key
) {
  ggmap::register_stadiamaps(
    key = stadia_maps_key
  )

  area <- c(
    left = min_long,
    bottom = min_lat,
    right = max_long,
    top = max_lat
  )

  ggmap::get_stadiamap(
    bbox = area,
    maptype = "alidade_smooth"
  )
}

get_basemap <- memoise::memoise(
  get_basemap_raw,
  cache = cachem::cache_disk(
    dir = fs::path(lp_path, "cache", "basemaps"),
    max_size = 0.5 * 1024^3, # 0.5 GB
    max_age = 365 * 24 * 60 * 60, # 1 year
    evict = "lru"
  )
)

#### Lookup #### ----

## Import the latest locality lookup from cl-out ----
# Argument dz_level: Allows you to choose whether lookup contains all datazones in localities
# default is F - datazones are not imported, there is one line per locality (125 rows)
# if changed to dz_level = TRUE, this shows all the datazones in each locality (6976 rows)

read_in_localities_raw <- function(dz_level = FALSE) {
  localities_lookup <- fs::dir_ls(
    path = "/conf/linkage/output/lookups/Unicode/Geography/HSCP Locality",
    regexp = "HSCP Localities_DZ11_Lookup_.+?\\.rds$"
  ) |>
    # Read in the most up to date lookup version
    max() |>
    readr::read_rds() |>
    dplyr::select(
      datazone2011,
      hscp_locality,
      hscp2019name,
      hscp2019,
      hb2019name,
      hb2019
    ) |>
    dplyr::mutate(hscp_locality = sub("&", "and", hscp_locality, fixed = TRUE))

  if (!dz_level) {
    localities_lookup <- dplyr::distinct(
      localities_lookup,
      hscp_locality,
      hscp2019name,
      hscp2019,
      hb2019name,
      hb2019
    )
  }

  return(localities_lookup)
}
read_in_localities <- memoise(read_in_localities_raw)

count_localities <- function(locality_lookup, hscp_name) {
  return(sum(locality_lookup[["hscp2019name"]] == hscp_name))
}

## Function to read in latest SPD file ----

# No arguments needed, just use read_in_latest_postcodes()
# The function pulls the latest "Scottish_Postcode_Directory_year_version.rds"

read_in_postcodes_raw <- function() {
  sdp_data <- fs::dir_ls(
    path = "/conf/linkage/output/lookups/Unicode/Geography/Scottish Postcode Directory",
    regexp = "\\.parquet$"
  ) |>
    # Read in the most up to date lookup version
    max() |>
    arrow::read_parquet(
      col_select = -c(hscp2019, hscp2019name, hb2019, hb2019name)
    )

  spd_with_localities <- dplyr::left_join(
    sdp_data,
    read_in_localities(dz_level = TRUE),
    by = dplyr::join_by(datazone2011),
    relationship = "many-to-one"
  )

  return(spd_with_localities)
}
read_in_postcodes <- memoise(read_in_postcodes_raw)

## Function to read in the latest population file by DZ ----

# No arguments needed, just use read_in_latest_dz_pops()
# Function pulls the latest DZ populations DataZone2011_pop_est_2011_Xyear.rds
# Then joins this with the localities lookup to match hscp_locality

read_in_dz_pops_raw <- function() {
  fs::dir_ls(
    glue(
      "/conf/linkage/output/lookups/Unicode/",
      "Populations/Estimates/"
    ),
    regexp = glue("DataZone2011_pop_est_2011_.+?\\.rds$")
  ) |>
    # Read in the most up-to-date lookup version
    max() |>
    read_rds() |>
    clean_names() |>
    select(
      -c(
        intzone2011,
        intzone2011name,
        ca2019,
        ca2019name,
        ca2018,
        ca2011,
        hscp2019,
        hscp2019name,
        hscp2018,
        hscp2016,
        hb2019,
        hb2019name,
        hb2018,
        hb2014
      )
    ) |>
    left_join(
      read_in_localities(dz_level = TRUE),
      by = join_by(datazone2011)
    ) |>
    mutate(year = as.integer(year))
}
read_in_dz_pops <- memoise(read_in_dz_pops_raw)

###No longer required with new re-based 2011 datazones

#read_in_dz_pops_proxy_year <- function() {
#  read_in_dz_pops() |>
#    filter(year == 2022L) |>
#    select(-year) |>
#    mutate(year = 2023L)
#}

## Function to read in latest population projections ----

# No arguments needed, just use read_in_pop_proj()
# Function pulls the latest projections HSCP2019_pop_proj....rds
# Then joins this with the hscp lookup to match hscp names

read_in_pop_proj_raw <- function() {
  pop_proj <- fs::dir_ls(
    glue(
      "/conf/linkage/output/lookups/Unicode/",
      "Populations/Projections/"
    ),
    regexp = glue("HSCP2019_pop_proj_20.+?_.+?\\.rds$")
  ) |>
    # Read in the most up-to-date lookup version
    max() |>
    read_rds() |>
    clean_names() |>
    select(year, hscp2019, age, sex, sex_name, pop) |>
    mutate(year = as.integer(year))

  # join with lookup so all hscp2019 names are the same
  hscp_lkp <- read_in_localities() |>
    select(hscp2019, hscp2019name) |>
    distinct()

  left_join(pop_proj, hscp_lkp, by = join_by(hscp2019))
}
read_in_pop_proj <- memoise(read_in_pop_proj_raw)

## Function to read and prepare HSCP locality shapefile ----
# Returns locality polygons for that HSCP in EPSG:4326 with wrapped names
read_in_all_hscp_locality_shapes_raw <- function() {
  lookups_dir <- fs::path("/conf/linkage/output/lookups/Unicode")
  shapefiles_dir <- fs::path(lookups_dir, "Geography", "Shapefiles")

  sf::read_sf(fs::path(
    shapefiles_dir,
    "HSCP Locality (Datazone2011 Base)",
    "HSCP_Locality.shp"
  )) |>
    sf::st_transform(4326) |>
    dplyr::select(hscp_local, HSCP_name, geometry) |>
    dplyr::mutate(
      hscp_locality = stringr::str_wrap(
        gsub("&", "and", hscp_local, fixed = TRUE),
        24
      ),
      hscp_local = stringr::str_wrap(hscp_local, 24)
    )
}
read_in_all_hscp_locality_shapes <- memoise::memoise(
  read_in_all_hscp_locality_shapes_raw
)

read_in_hscp_locality_shapes_raw <- function(HSCP) {
  read_in_all_hscp_locality_shapes() |>
    dplyr::filter(HSCP_name == HSCP)
}
read_in_hscp_locality_shapes <- memoise::memoise(
  read_in_hscp_locality_shapes_raw
)

#### Functions for ScotPHO data ####

## ScotPHO data cleaning function ----

# Renames localities so they can match onto lookup
# Removes unwanted areas like council area and IZ

clean_scotpho_dat <- function(data) {
  data |>
    filter(area_type != "Council area", area_type != "Intermediate zone") |>
    mutate(
      area_name = gsub("&", "and", area_name, fixed = TRUE),
      area_name = if_else(
        area_name == "Renfrewshire West",
        "West Renfrewshire",
        area_name
      ),
      area_type = if_else(area_type == "HSC partnership", "HSCP", area_type),
      area_type = if_else(area_type == "HSC locality", "Locality", area_type)
    )
}

## Time trend function for ScotPHO data ----

# Creates a time trend for chosen locality, HSCP, HB and Scotland with confidence interval ribbons
# Data must first be cleaned using clean_scotpho_dat function
# Uses variable "period_short" which must be created - this is a shortened version of the "period" column in ScotPHO data
# ex: mutate(period_short = gsub("to", "-", substr(period, 1, 12)))
# Uses objects "LOCALITY", "HSCP" and "HB" to filter - these must be specified earlier in script

# Arguments:
# data: data to use for chart
# chart_title, xaxis_title, yaxis_title : titles for chart, x axis and y axis
# string_wrap: number of characters after which to "wrap" the x axis labels
# (ScotPHO data uses year aggregates which don't always fit on axis unless wrapped)
# rotate_xaxis: default F, if labels still don't fit even with wrapping (prev argument), labels can be rotated

scotpho_time_trend <- function(
  data,
  chart_title,
  xaxis_title,
  yaxis_title,
  string_wrap,
  rotate_xaxis = FALSE,
  trend_years = 10
) {
  # rotate axis criteria if T/F
  if (rotate_xaxis) {
    rotation <- element_text(angle = 45, hjust = 1)
  } else {
    rotation <- element_text(angle = 0)
  }

  # filter and reorder data
  data |>
    filter(
      (area_name == LOCALITY & area_type == "Locality") |
        (area_name == HSCP & area_type == "HSCP") |
        area_name == HB |
        area_name == "Scotland"
    ) |>
    filter(year >= max(year) - trend_years) |>
    mutate(
      area_type = factor(
        area_type,
        levels = c("Locality", "HSCP", "Health board", "Scotland")
      ),
      area_name = fct_reorder(
        as.factor(str_wrap(area_name, 23)),
        as.numeric(area_type)
      )
    ) |>
    # plot
    ggplot(aes(
      x = str_wrap(period_short, width = string_wrap),
      y = measure,
      group = area_name,
      fill = area_name,
      linetype = area_type
    )) +
    geom_line(aes(colour = area_name), linewidth = 1) +
    geom_point(aes(colour = area_name), size = 2) +
    geom_ribbon(
      aes(
        x = str_wrap(period_short, width = string_wrap),
        ymin = lower_confidence_interval,
        ymax = upper_confidence_interval
      ),
      alpha = 0.1
    ) +
    scale_fill_manual(values = palette) +
    scale_colour_manual(values = palette) +
    scale_y_continuous(labels = scales::comma) +
    theme_profiles() +
    expand_limits(y = 0) +
    labs(
      title = chart_title,
      x = xaxis_title,
      y = yaxis_title,
      caption = "Source: ScotPHO"
    ) +
    theme(axis.text.x = rotation) +
    guides(
      linetype = "none",
      shape = "none",
      fill = "none",
      colour = guide_legend(nrow = 1, byrow = TRUE)
    )
}


scotpho_time_trend_HSCP <- function(
  data,
  chart_title,
  xaxis_title,
  yaxis_title,
  string_wrap,
  rotate_xaxis = FALSE
) {
  # rotate axis criteria if T/F
  if (rotate_xaxis) {
    rotation <- element_text(angle = 45, hjust = 1)
  } else {
    rotation <- element_text(angle = 0)
  }

  # filter and reorder data
  data |>
    filter(
      (area_name == HSCP & area_type == "HSCP") |
        (area_name == HB & area_type == "Health board") |
        (area_name == "Scotland" & area_type == "Scotland")
    ) |>
    filter(year >= max(year) - 10) |>
    mutate(
      area_type = factor(
        area_type,
        levels = c("HSCP", "Health board", "Scotland")
      ),
      area_name = if_else(HSCP == HB & area_name == HSCP,
        paste0(area_name, " (", area_type, ")"), area_name),
      area_name = fct_reorder(
        as.factor(str_wrap(area_name, 23)),
        as.numeric(area_type)
      )
    ) |>
    # plot
    ggplot(aes(
      x = str_wrap(period_short, width = string_wrap),
      y = measure,
      group = area_name,
      fill = area_name,
      linetype = area_type
    )) +
    geom_line(aes(colour = area_name), linewidth = 1) +
    geom_point(aes(colour = area_name), size = 2) +
    geom_ribbon(
      aes(
        x = str_wrap(period_short, width = string_wrap),
        ymin = lower_confidence_interval,
        ymax = upper_confidence_interval
      ),
      alpha = 0.1
    ) +
    scale_fill_manual(values = palette) +
    scale_colour_manual(values = palette) +
    theme_profiles() +
    expand_limits(y = 0) +
    labs(
      title = chart_title,
      x = xaxis_title,
      y = yaxis_title,
      caption = "Source: ScotPHO"
    ) +
    theme(axis.text.x = rotation) +
    guides(
      linetype = "none",
      shape = "none",
      fill = "none",
      colour = guide_legend(nrow = 1, byrow = TRUE)
    )
}

## Bar chart function for ScotPHO data ----

# Creates a horizontal bar chart comparing the last time period of data across
# the HSCP, HB, and Scotland
# Data must first be cleaned using clean_scotpho_dat function
# Uses object "HSCP" and vector "other_locs" (other localities in HSCP) to filter
# these must be specified earlier in script

# Arguments:
# data: data to use for chart
# chart_title, xaxis_title : titles for chart and x axis

scotpho_bar_chart <- function(data, chart_title, xaxis_title) {
  data_for_plot <- data |>
    filter(year == max(year)) |>
    filter(
      (area_name %in%
        c(LOCALITY, other_locs$hscp_locality) &
        area_type == "Locality") |
        (area_name == HSCP & area_type == "HSCP") |
        (area_name == HB & area_type == "Health board") |
        (area_name == "Scotland" & area_type == "Scotland")
    ) |>
    mutate(
      text_highlight = area_name == LOCALITY,
      area_type = factor(
        area_type,
        levels = c("Locality", "HSCP", "Health board", "Scotland")
      ),
      area_name = if_else(HSCP == HB & area_name == HSCP,
        paste0(area_name, " (", area_type, ")"), area_name),
      area_name = fct_reorder(as.factor(str_wrap(area_name, 28)), measure)
    ) |>
    arrange(area_name)

  ggplot(data_for_plot) +
    aes(y = area_name, fill = area_type, weight = measure) +
    geom_bar(colour = "white") +
    scale_fill_manual(values = palette) +
    theme_profiles() +
    theme(
      axis.text.y = element_text(
        colour = if_else(data_for_plot$text_highlight, "red", "black"),
        face = if_else(data_for_plot$text_highlight, "bold", "plain")
      )
    ) +
    labs(
      title = chart_title,
      x = xaxis_title,
      y = " ",
      fill = " ",
      caption = "Source: ScotPHO"
    ) +
    geom_errorbar(
      aes(xmin = lower_confidence_interval, xmax = upper_confidence_interval),
      width = 0.2,
      position = position_dodge(width = 1)
    )
}


scotpho_bar_chart_HSCP <- function(data, chart_title, xaxis_title) {
  data_for_plot <- data |>
    filter(year == max(year)) |>
    filter(
      (area_name %in% c(other_locs$hscp_locality) & area_type == "Locality") |
        (area_name == HSCP & area_type == "HSCP") |
        (area_name == HB & area_type == "Health board") |
        (area_name == "Scotland" & area_type == "Scotland")
    ) |>
    mutate(
      text_highlight = area_name == HSCP & area_type == "HSCP",
      area_type = factor(
        area_type,
        levels = c("Locality", "HSCP", "Health board", "Scotland")
      ),
      area_name = if_else(HSCP == HB & area_name == HSCP,
        paste0(area_name, " (", area_type, ")"), area_name),
      area_name = fct_reorder(as.factor(str_wrap(area_name, 28)), measure)
    ) |>
    arrange(area_name)

  ggplot(data_for_plot) +
    aes(y = area_name, fill = area_type, weight = measure) +
    geom_bar(colour = "white") +
    scale_fill_manual(values = palette) +
    theme_profiles() +
    theme(
      axis.text.y = element_text(
        colour = if_else(data_for_plot$text_highlight, "red", "black")
      )
    ) +
    labs(
      title = chart_title,
      x = xaxis_title,
      y = " ",
      fill = " ",
      caption = "Source: ScotPHO"
    ) +
    geom_errorbar(
      aes(xmin = lower_confidence_interval, xmax = upper_confidence_interval),
      width = 0.2,
      position = position_dodge(width = 1)
    )
}

## Checking for missing data
check_missing_data_scotpho <- function(data) {
  data |>
    filter(area_type == "Locality") |>
    filter(year == max(year)) |>
    right_join(read_in_localities(), by = c("area_name" = "hscp_locality")) |>
    filter(is.na(indicator)) |>
    select(area_name, hscp2019name)
}


check_missing_data_scotpho_hscp <- function(data) {
  hscps <- read_in_localities() |>
    distinct(hscp2019name)
  data |>
    filter(area_type == "HSCP") |>
    filter(year == max(year, na.rm = TRUE)) |>
    right_join(hscps, by = c("area_name" = "hscp2019name")) |>
    filter(is.na(indicator)) |>
    distinct(area_name)
}

### Unscheduled care functions - can be used across other topics ### ----

# Reformat age groups to specific strings shown i.e. add spaces
age_group_1 <- function(age_group) {
  dplyr::case_match(
    age_group,
    c("<18", "0-17") ~ "0 - 17",
    c("18-24", "25-29", "30-34", "35-39", "40-44") ~ "18 - 44",
    c("45-49", "50-54", "55-59", "60-64") ~ "45 - 64",
    c("65-69", "70-74") ~ "65 - 74",
    c("75-79", "80-84", "85-89", "90-94", "95-99", "Over 100", "100+") ~ "75+",
    .default = "NA"
  )
}

# Bin ages in the required size for unscheduled care indicators
age_group_2 <- function(age) {
  dplyr::case_when(
    dplyr::between(age, 0, 17) ~ "0 - 17",
    dplyr::between(age, 18, 44) ~ "18 - 44",
    dplyr::between(age, 45, 64) ~ "45 - 64",
    dplyr::between(age, 65, 74) ~ "65 - 74",
    age >= 75 ~ "75+"
  )
}

# reformat partnership names # 1

ptsp <- function(partnership) {
  dplyr::case_match(
    partnership,
    "Borders" ~ "Scottish Borders",
    "Orkney" ~ "Orkney Islands",
    "Shetland" ~ "Shetland Islands",
    "Edinburgh City" ~ "Edinburgh",
    "City of Edinburgh" ~ "Edinburgh",
    "Perth & Kinross" ~ "Perth and Kinross",
    "Clackmannanshire" ~ "Clackmannanshire and Stirling",
    "Stirling" ~ "Clackmannanshire and Stirling",
    "Na h-Eileanan Siar" ~ "Western Isles",
    "Comhairle nan Eilean Siar" ~ "Western Isles",
    .default = partnership
  )
}

hbres <- function(hbres_currentdate) {
  dplyr::case_match(
    hbres_currentdate,
    "S08000015" ~ "NHS Ayrshire & Arran",
    "S08000016" ~ "NHS Borders",
    "S08000017" ~ "NHS Dumfries & Galloway",
    "S08000029" ~ "NHS Fife",
    "S08000019" ~ "NHS Forth Valley",
    "S08000020" ~ "NHS Grampian",
    "S08000031" ~ "NHS Greater Glasgow & Clyde",
    "S08000022" ~ "NHS Highland",
    "S08000032" ~ "NHS Lanarkshire",
    "S08000024" ~ "NHS Lothian",
    "S08000025" ~ "NHS Orkney",
    "S08000026" ~ "NHS Shetland",
    "S08000030" ~ "NHS Tayside",
    "S08000028" ~ "NHS Western Isles",
    .default = "Other"
  )
}

# Define a function to save multiple dataframes to an Excel workbook
save_dataframes_to_excel <- function(dataframes, sheet_names, file_path) {
  # Create a new workbook using openxlsx2
  wb <- openxlsx2::wb_workbook()

  # Loop over each dataframe and corresponding sheet name
  for (i in seq_along(dataframes)) {
    # Define the used columns
    cols_to_read <- seq_len(ncol(dataframes[[i]]))

    # Define the header range
    header_range <- openxlsx2::wb_dims(rows = 1, cols = cols_to_read)

    wb <- wb |>
      # Add a worksheet
      openxlsx2::wb_add_worksheet(sheet = sheet_names[[i]]) |>
      # Write data
      openxlsx2::wb_add_data(x = dataframes[[i]]) |>
      # Style the header bold
      openxlsx2::wb_add_font(dims = header_range, bold = TRUE) |>
      # Set column widths to auto
      openxlsx2::wb_set_col_widths(cols = cols_to_read, widths = "auto")
  }

  # Create the directories if they don't exist
  fs::dir_create(fs::path_dir(file_path), mode = "u=rwx,g=rwx,o=rx")

  # Save the workbook to a file
  openxlsx2::wb_save(wb, file = file_path, overwrite = TRUE)
}


# flextable function

lp_flextable_theme <- function(ft) {
  ft %>%
    bold(part = "header") %>%
    bg(bg = "#43358B", part = "header") %>%
    color(color = "white", part = "header") %>%
    height(height = 0.236, part = "body") %>%
    hrule(rule = "atleast", part = "body") %>%
    align(align = "center", part = "header") %>%
    valign(valign = "center", part = "header") %>%
    valign(valign = "top", part = "body") %>%
    colformat_num(big.mark = "") %>%
    fontsize(size = 10, part = "all") %>%
    border(
      border = fp_border_default(color = "#000000", width = 0.5),
      part = "all"
    )
}

add_cover_page <- function(
  document_path,
  cover_page_path,
  main_title,
  date = format(Sys.Date(), "%d/%m/%Y"),
  subtitle = ""
) {
  # Load and update cover page
  cover_page <- cover_page_path |>
    officer::read_docx() |>
    officer::body_replace_all_text("Publication title", main_title) |>
    officer::body_replace_all_text("Subtitle", subtitle) |>
    officer::body_replace_all_text("DD Month YYYY", date)

  # Extract document name and folder
  document_name <- fs::path_file(document_path)
  document_folder <- fs::path_dir(document_path)

  # Sanitize and apply custom replacements
  esc_char_document_name <- document_name |>
    fs::path_sanitize() |>
    stringr::str_replace_all("[&\\- ]", "_")

  # Build new path and rename original file
  esc_char_document_path <- fs::path(document_folder, esc_char_document_name)
  fs::file_move(document_path, esc_char_document_path)

  # Convert document to XML for merging
  xml_elt <- esc_char_document_path |>
    officer::block_pour_docx() |>
    officer::to_wml(add_ns = TRUE)

  # Ensure XML references match sanitized path
  if (stringr::str_detect(xml_elt, esc_char_document_path)) {
    xml_elt <- stringr::str_replace_all(
      xml_elt,
      stringr::fixed(esc_char_document_path),
      esc_char_document_path
    )
  }

  # Merge cover page and report
  cover_page |>
    officer::cursor_end() |>
    officer::body_add_break() |>
    officer::body_add_xml(str = xml_elt) |>
    officer::set_doc_properties(title = main_title) |>
    print(esc_char_document_path)

  # Restore original filename
  fs::file_move(esc_char_document_path, document_path)
}


create_testing_chapter <- function(chapters_oi, hscp_oi, output_directory) {
  chapter_environment <- environment()
  source <- function(file, ...) base::source(file, local = chapter_environment, ...)
  scotpho_time_trend_HSCP <- scotpho_time_trend_HSCP
  environment(scotpho_time_trend_HSCP) <- environment()
  scotpho_bar_chart_HSCP <- scotpho_bar_chart_HSCP
  environment(scotpho_bar_chart_HSCP) <- environment()
  output_dir <- output_directory

  HSCP <- hscp_oi

  lookup <- read_in_localities()
  HB <- unique(lookup$hb2019name[lookup$hscp2019name == HSCP])

  if ("summary_table.Rmd" %in% chapters_oi) {
    # Demographics ----
    source("chapter_data_scripts/demographics/01_demographics_population.R")
    source("chapter_data_scripts/demographics/02_demographics_simd.R")

    # Housing ----
    source("chapter_data_scripts/households/households_code.R")

    # Services ----
    source("chapter_data_scripts/services/02_services_data_manipulation_and_table.R")
    source("chapter_data_scripts/services/03_service_hscp_map.R")

    # Population Health ----
    source("chapter_data_scripts/population_health/03_population_health_outputs.R")

    # Lifestyle & Risk Factors ----
    source("chapter_data_scripts/lifestyle_and_risk_factors/02_lifestyle_and_risk_factors_outputs.R")

    # Unscheduled Care ----
    source("chapter_data_scripts/unscheduled_care/02_unscheduled_care_outputs.R")
  } else {
    if ("demographics.Rmd" %in% chapters_oi) {
      # Demographics ----
      source("chapter_data_scripts/demographics/01_demographics_population.R")
      source("chapter_data_scripts/demographics/02_demographics_simd.R")
    }

    if ("housing.Rmd" %in% chapters_oi) {
      # Housing ----
      source("chapter_data_scripts/households/households_code.R")
    }

    if ("services.Rmd" %in% chapters_oi) {
      # Services ----
      source("chapter_data_scripts/services/02_services_data_manipulation_and_table.R")
      source("chapter_data_scripts/services/03_service_hscp_map.R")
    }

    if ("population_health.Rmd" %in% chapters_oi) {
      # Population Health ----
      source("chapter_data_scripts/population_health/03_population_health_outputs.R")
    }

    if ("lifestyle_risk_factors.Rmd" %in% chapters_oi) {
      # Lifestyle & Risk Factors ----
      source("chapter_data_scripts/lifestyle_and_risk_factors/02_lifestyle_and_risk_factors_outputs.R")
    }

    if ("unscheduled_care.Rmd" %in% chapters_oi) {
      # Unscheduled Care ----
      source("chapter_data_scripts/unscheduled_care/02_unscheduled_care_outputs.R")
    }
  }

  # Appendices ----
  source("helper_scripts/tables_for_appendix.R")

  chapters_oi_name <- chapters_oi %>%
    gsub(".Rmd", "", .) %>%
    paste(collapse = " ")

  # read _bookdown.yaml file
  yaml_file <- yaml::read_yaml("bookdown_rmd_files/_bookdown.yaml")

  # change included chapters to relevant chapter(s) only + index.Rmd (sets formatting)
  yaml_file$rmd_files <- unique(c("index.Rmd", chapters_oi, "appendix.Rmd"))

  # write temporary yaml with relevant chapters to be used in rendering
  yaml::write_yaml(yaml_file, path(tempdir(), "_practice_chapter_temp.yaml"))

  output_doc_name <- glue(
    "{HSCP} - HSCP Profile {chapters_oi_name} Practice Chapter.docx"
  )

  # render test chapter
  bookdown::render_book(
    input = "bookdown_rmd_files",
    output_file = path(output_dir, output_doc_name),
    new_session = FALSE,
    envir = environment(),
    config_file = path(tempdir(), "_practice_chapter_temp.yaml")
  )

  document_path <- path(output_dir, output_doc_name)

  if ("summary_table.Rmd" %in% chapters_oi) {
    orient(document_path)
  }

  return(document_path)
}


orient <- function(document_path) {
  doc <- officer::read_docx(document_path) |>
    officer::cursor_begin()

  # Define sections: each with a start keyword and orientation
  sections <- list(
    list(keyword = "{{contents_anchor}}", orientation = "portrait"),
    list(keyword = "{{summary_anchor}}", orientation = "landscape"),
    list(keyword = "{{main_anchor}}", orientation = "portrait")
  )

  # Loop through sections and apply orientation
  for (sec in sections) {
    # Move cursor to the start of this section
    doc <- officer::cursor_reach(doc, keyword = sec$keyword, fixed = TRUE)

    # Apply section break + orientation
    if (sec$orientation == "landscape") {
      doc <- officer::body_end_section_landscape(doc)
    } else {
      doc <- officer::body_end_section_portrait(doc)
    }

    # Remove anchors
    # Move cursor back to the anchor keyword
    doc <- officer::cursor_reach(doc, keyword = sec$keyword, fixed = TRUE)

    # remove anchors
    doc <- officer::body_replace_all_text(
      doc,
      old_value = sec$keyword,
      new_value = "",
      fixed = TRUE
    )
  }

  print(doc, target = document_path)
}


move_profile_to_stats <- function(document_path, output_path) {
  staged_path <- tempfile(
    pattern = ".lp-profile-",
    tmpdir = fs::path_dir(output_path),
    fileext = ".docx"
  )
  on.exit(unlink(staged_path), add = TRUE)

  fs::file_copy(document_path, staged_path)
  fs::file_chown(staged_path, group_id = "LIST_analytics")

  if (!file.rename(staged_path, output_path)) {
    stop("Could not replace the existing profile: ", output_path, call. = FALSE)
  }

  output_path
}

collect_data_workbook_tables <- function(hscp_environment) {
  with(new.env(parent = hscp_environment), {
    filter_hscp <- function(data, column) {
      dplyr::filter(data, .data[[column]] == .env$HSCP, area_type == "HSCP")
    }

    tables <- list(
      Population_Estimates = population_estimates,
      Population_Projections = pop_proj_dat,
      SIMD_HSCP_2022 = simd_perc_breakdown,
      SIMD_Domains_2016 = simd2016_dom,
      SIMD_Domains_2022 = simd2020_dom,
      Care_Home = markers_care_home,
      Emergency_Dep = markers_emergency_dep,
      GP = markers_gp,
      Minor_Injuries_Unit = markers_miu,
      Housing_Data = house_dat1,
      Housing_Council_Tax_Band = house_dat2,
      Life_Expectancy = filter_hscp(life_exp, "area_name"),
      Deaths_Aged_15_44 = filter_hscp(deaths_15_44, "area_name"),
      Long_Term_Conditions = dplyr::filter(ltc, hscp2019name == .env$HSCP),
      Cancer_Registrations = filter_hscp(cancer_reg, "area_name"),
      Early_Deaths_Cancer = filter_hscp(early_deaths_cancer, "area_name"),
      Asthma_Hospitalisations = filter_hscp(asthma_hosp, "area_name"),
      CHD_Hospitalisations = filter_hscp(chd_hosp, "area_name"),
      COPD_Hospitalisations = filter_hscp(copd_hosp, "area_name"),
      MH_Prescriptions = filter_hscp(adp_presc, "area_name"),
      Alcohol_Admissions = filter_hscp(alcohol_hosp, "area_name"),
      Alcohol_Deaths = filter_hscp(alcohol_deaths, "area_name"),
      Drug_Admissions = filter_hscp(drug_hosp, "area_name"),
      Bowel_Screening = filter_hscp(bowel_screening, "area_name"),
      Emergency_Admissions = filter_hscp(emergency_adm_areas, "location"),
      Emergency_Admissions_Age = emergency_adm_age,
      Unscheduled_Bed_Days = filter_hscp(bed_days_areas, "location"),
      Unscheduled_Bed_Days_Age = bed_days_age,
      AE_attendances = filter_hscp(ae_att_areas, "location"),
      AE_attendances_Age = ae_att_age,
      Readmissions = filter_hscp(readmissions_areas, "location"),
      Readmissions_Age = readmissions_age,
      Delayed_Discharge = filter_hscp(delayed_disch_areas, "location"),
      Fall_Admissions = filter_hscp(falls_areas, "location"),
      Preventable_admission_PPA = filter_hscp(ppa_areas, "location"),
      psych_admissions = filter_hscp(psych_hosp, "area_name"),
      MH_bed_days = filter_hscp(bed_days_mh_areas, "location"),
      bed_days_mh_age = bed_days_mh_age
    )

    purrr::map(tables, function(table) {
      table[["HSCP"]] <- rep(HSCP, nrow(table))
      table
    })
  })
}

collect_sdc_workbook_tables <- function(hscp_environment) {
  with(new.env(parent = hscp_environment), {
    small_counts <- function(data, indicator, ...) {
      data |>
        dplyr::select(...) |>
        dplyr::filter(n < 10L) |>
        dplyr::mutate(
          HSCP = .env$HSCP,
          name = .env$indicator,
          .before = dplyr::everything()
        )
    }

    smr01_based <- purrr::imap(
      list(
        Preventable_Admissions_PPA = ppa_areas,
        Emergency_Admissions = emergency_adm_areas,
        Unscheduled_Bed_Days = bed_days_areas,
        Readmissions = readmissions_areas,
        AE_attendances = ae_att_areas,
        Delayed_Discharges = delayed_disch_areas,
        Fall_Admissions = falls_areas,
        MH_bed_days = bed_days_mh_areas
      ),
      \(data, name) {
        count_column <- if (name == "Readmissions") "read_28" else "n"
        small_counts(
          dplyr::filter(data, location == .env$HSCP, area_type == "HSCP"),
          name,
          financial_year,
          n = dplyr::all_of(count_column)
        )
      }
    )

    smr01_age <- purrr::imap(
      list(
        Emergency_Admissions_Age = emergency_adm_age,
        Unscheduled_Bed_Days_Age = bed_days_age,
        Readmissions_Age = readmissions_age,
        AE_Attendances_Age = ae_att_age,
        Bed_Days_MH_Age = bed_days_mh_age
      ),
      \(data, name) {
        count_column <- switch(
          name,
          Emergency_Admissions_Age = "adm",
          Unscheduled_Bed_Days_Age = "bed_days",
          Readmissions_Age = "read_28",
          AE_Attendances_Age = "attendances",
          Bed_Days_MH_Age = "bed_days"
        )
        small_counts(
          data,
          name,
          financial_year,
          age_group,
          n = dplyr::all_of(count_column)
        )
      }
    )

    ltc <- list(
      Long_Term_Conditions = small_counts(
        ltc_multimorbidity,
        "Long_Term_Conditions",
        measure = total_ltc,
        age_group,
        n = people
      ),
      LTC_Types = small_counts(
        ltc_types,
        "LTC_Types",
        measure = key,
        n = value
      ),
      LTC_Top_5_Prevalence = small_counts(
        top5ltc_hscp,
        "LTC_Top_5_Prevalence",
        measure = Prevalence,
        n = hscp_n
      )
    )

    list(
      SMR01_based = purrr::list_rbind(smr01_based),
      SMR01_Age_Groups = purrr::list_rbind(smr01_age),
      LTCs_Age_Groups = purrr::list_rbind(ltc)
    )
  })
}

write_hscp_workbook <- function(tables, output_path, type) {
  fs::dir_create(fs::path_dir(output_path), mode = "u=rwx,g=rwx,o=rx")
  staged_dir <- tempfile(
    pattern = ".lp-workbook-",
    tmpdir = fs::path_dir(output_path)
  )
  fs::dir_create(staged_dir, mode = "u=rwx,g=,o=")
  on.exit(fs::dir_delete(staged_dir), add = TRUE)
  staged_path <- fs::path(staged_dir, basename(output_path))

  if (type == "sdc") {
    save_dataframes_to_excel(
      dataframes = unname(tables),
      sheet_names = names(tables),
      file_path = staged_path
    )
    if (
      !file.exists(staged_path) ||
        !("[Content_Types].xml" %in%
          utils::unzip(
            staged_path,
            list = TRUE
          )$Name)
    ) {
      stop("Could not save workbook: ", output_path, call. = FALSE)
    }
  } else {
    wb <- openxlsx::createWorkbook()
    purrr::iwalk(tables, function(data, sheet) {
      openxlsx::addWorksheet(wb, sheetName = sheet)
      openxlsx::writeData(wb, sheet = sheet, x = data)
      openxlsx::setColWidths(
        wb,
        sheet = sheet,
        cols = seq_len(ncol(data)),
        widths = "auto"
      )
    })
    openxlsx::addWorksheet(wb, sheetName = "Index")
    openxlsx::writeData(
      wb,
      sheet = "Index",
      x = data.frame(Sheet_name = names(tables))
    )
    if (
      !isTRUE(openxlsx::saveWorkbook(
        wb,
        staged_path,
        overwrite = TRUE,
        returnValue = TRUE
      ))
    ) {
      stop("Could not save workbook: ", output_path, call. = FALSE)
    }
  }

  phstemplates::apply_sensitivity_label(staged_path, "OFFICIAL_SENSITIVE_VMO")
  fs::file_chown(staged_path, group_id = "LIST_analytics")
  if (!file.rename(staged_path, output_path)) {
    stop(
      "Could not publish workbook: ",
      output_path,
      call. = FALSE
    )
  }
  output_path
}

# Generate one profile per partnership using shared readers and isolated chapter environments.
build_profiles <- function(
  hscps,
  output_dir,
  progress = function(event) NULL,
  create_sdc = FALSE,
  create_data_workbook = FALSE
) {
  if (!fs::dir_exists(output_dir) ||
      !fs::file_access(output_dir, mode = c("write", "execute"))) {
    stop("Output directory is not writable: ", output_dir, call. = FALSE)
  }
  hscps <- unique(hscps)
  lookup <- read_in_localities()
  unknown <- setdiff(hscps, lookup$hscp2019name)
  if (length(unknown) > 0L || length(hscps) == 0L) {
    stop("No HSCPs selected or unknown HSCPs: ", toString(unknown), call. = FALSE)
  }
  rlang::check_installed("phstemplates", version = "1.3.0")
  common_environment <- new.env(parent = environment(build_profiles))
  common_environment$lookup <- lookup
  common_environment$output_dir <- output_dir
  common_environment$hscp_list <- hscps
  old_cfg <- httr::set_config(httr::config(connecttimeout = 15, timeout = 90))
  on.exit(httr::set_config(old_cfg, override = TRUE), add = TRUE)
  temp_root <- fs::file_temp(pattern = "lp-profile-build-")
  fs::dir_create(temp_root)
  on.exit(fs::dir_delete(temp_root), add = TRUE)
  inputs_dir <- fs::path(temp_root, "inputs")
  documents_dir <- fs::path(temp_root, "docs")
  fs::dir_create(c(inputs_dir, documents_dir))
  bookdown_dir <- fs::path(inputs_dir, "bookdown_rmd_files")
  fs::dir_copy("bookdown_rmd_files", bookdown_dir)
  temp_cover_page <- fs::path(inputs_dir, "phs-mngtinfo-coverV2.docx")
  fs::file_copy(fs::path(lp_path, "templates", "phs-mngtinfo-coverV2.docx"), temp_cover_page)
  section_scripts <- c(
    "chapter_data_scripts/demographics/01_demographics_population.R",
    "chapter_data_scripts/demographics/02_demographics_simd.R",
    "chapter_data_scripts/households/households_code.R",
    "chapter_data_scripts/services/02_services_data_manipulation_and_table.R",
    "chapter_data_scripts/services/03_service_hscp_map.R",
    "chapter_data_scripts/population_health/03_population_health_outputs.R",
    "chapter_data_scripts/lifestyle_and_risk_factors/02_lifestyle_and_risk_factors_outputs.R",
    "chapter_data_scripts/unscheduled_care/02_unscheduled_care_outputs.R",
    "helper_scripts/tables_for_appendix.R"
  )
  workbook_types <- c(if (create_sdc) "sdc", if (create_data_workbook) "data_workbook")
  generate_profile <- function(hscp) {
    hscp_environment <- new.env(parent = common_environment)
    hscp_environment$HSCP <- hscp
    hscp_environment$HB <- unique(lookup$hb2019name[lookup$hscp2019name == hscp])
    hscp_environment$source <- function(file, ...) {
      base::source(file, local = hscp_environment, ...)
    }
    for (helper in c("scotpho_time_trend_HSCP", "scotpho_bar_chart_HSCP")) {
      f <- get(helper, envir = common_environment)
      environment(f) <- hscp_environment
      assign(helper, f, envir = hscp_environment)
    }
    if (fs::dir_exists(documents_dir)) fs::dir_delete(documents_dir)
    fs::dir_create(documents_dir)
    sys.source(section_scripts[[1L]], envir = hscp_environment)
    if (create_data_workbook) {
      hscp_environment$population_estimates <- dplyr::filter(
        hscp_environment$pops, hscp2019name == hscp, hscp_locality == "Partnership Total"
      )
    }
    purrr::walk(section_scripts[-1L], sys.source, envir = hscp_environment)
    data_tables <- if (create_data_workbook) purrr::safely(collect_data_workbook_tables)(hscp_environment)
    sdc_tables <- if (create_sdc) purrr::safely(collect_sdc_workbook_tables)(hscp_environment)
    main_title <- paste0(gsub("[/\\\\]", "-", hscp), " - HSCP Profile")
    output_filename <- paste0(main_title, ".docx")
    temp_document <- bookdown::render_book(
      input = bookdown_dir,
      output_dir = documents_dir,
      output_file = output_filename,
      new_session = FALSE,
      output_format = "officedown::rdocx_document",
      config_file = "_bookdown.yaml",
      envir = hscp_environment
    )
    orient(temp_document)
    add_cover_page(temp_document, temp_cover_page, main_title)
    phstemplates::apply_sensitivity_label(temp_document, "OFFICIAL_SENSITIVE_VMO")
    list(
      output_path = move_profile_to_stats(temp_document, fs::path(output_dir, output_filename)),
      data_tables = data_tables,
      sdc_tables = sdc_tables
    )
  }
  make_row <- function(hscp, type, result, position, skipped = FALSE) {
    status <- if (skipped) "skipped" else if (is.null(result$error)) "succeeded" else "failed"
    output_path <- if (status == "succeeded") as.character(result$result) else NA_character_
    error <- if (status == "succeeded") NA_character_ else conditionMessage(result$error)
    progress(list(type = type, hscp = hscp, position = position,
      total = length(hscps), status = status, output_path = output_path, error = error))
    tibble::tibble(hscp = hscp, type = type, status = status, output_path = output_path, error = error)
  }
  results <- purrr::map(seq_along(hscps), function(position) {
    hscp <- hscps[[position]]
    progress(list(type = "hscp_profile", hscp = hscp, position = position,
      total = length(hscps), status = "running"))
    result <- purrr::safely(generate_profile)(hscp)
    word <- make_row(hscp, "hscp_profile",
      list(result = result$result$output_path, error = result$error), position)
    workbooks <- purrr::map(workbook_types, function(type) {
      if (!is.null(result$error)) {
        return(make_row(hscp, type, list(error = simpleError("Word profile failed.")), position, skipped = TRUE))
      }
      progress(list(type = type, hscp = hscp, position = position, total = length(hscps), status = "running"))
      collected <- result$result[[if (type == "sdc") "sdc_tables" else "data_tables"]]
      if (!is.null(collected$error)) return(make_row(hscp, type, collected, position))
      subdirectory <- if (type == "sdc") "SDC" else "background data"
      suffix <- if (type == "sdc") " - HSCP Profile SDC highlight.xlsx" else " - HSCP Profile data.xlsx"
      target <- fs::path(output_dir, subdirectory, paste0(gsub("[/\\\\]", "-", hscp), suffix))
      written <- purrr::safely(write_hscp_workbook)(collected$result, target, type)
      make_row(hscp, type, written, position)
    })
    list(word = word, workbooks = purrr::list_rbind(workbooks))
  })
  rows <- purrr::list_rbind(purrr::map(results, "word"))
  workbook_rows <- purrr::list_rbind(purrr::map(results, "workbooks"),
    ptype = tibble::tibble(hscp = character(), type = character(), status = character(),
      output_path = character(), error = character()))
  list(total = nrow(rows), succeeded = sum(rows$status == "succeeded"),
    failed = sum(rows$status == "failed"), results = rows, workbook_results = workbook_rows,
    workbook_failed = sum(workbook_rows$status == "failed"),
    workbook_skipped = sum(workbook_rows$status == "skipped"))
}

report_build_outcome <- function(outcome) {
  outputs <- bind_rows(
    transmute(outcome$results, type = "Word", name = hscp, status, error),
    transmute(
      outcome$workbook_results,
      type = if_else(type == "sdc", "SDC", "Background workbook"),
      name = hscp,
      status,
      error
    )
  )

  cli::cli_h1("Build outcome")
  print(with(
    outputs,
    table(
      type,
      factor(status, levels = c("succeeded", "failed", "skipped")),
      dnn = c("Output", "Status")
    )
  ))

  failed <- filter(outputs, status != "succeeded")
  if (nrow(failed) > 0L) {
    purrr::pwalk(failed, \(type, name, status, error) {
      cli::cli_alert_danger("{name} ({type}, {status}): {error}")
    })
    cli::cli_abort("Some requested outputs were not generated.")
  }
}