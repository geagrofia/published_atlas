# Shared setup: source this at the top of every chapter -----------------------
#   source(here::here("R", "setup.R"))

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(sf)
  library(terra)
  library(tidyterra)
  library(ggspatial)
  library(here)
  library(patchwork)
  library(knitr)
  library(kableExtra)
  library(ggrepel)
  library(tidyverse)
  library(readODS)
  library(ggtext)
  library(NMdata)
  library(ggmultiglyph)
  library(DT)
  library(geojsonsf)
  library(scales)
})

source(here::here("R", "map_theme.R"))
source(here::here("R", "plot_map.R"))
source(here::here("R", "plot_map_raster.R"))
source(here::here("R", "plot_map_raster_grid.R"))
source(here::here("R", "plot_map_grid.R"))
source(here::here("R", "geom_tileglyph_function.R"))
source(here::here("R", "tables.R"))
source(here::here("R", "hatch.R"))
source(here::here("R", "plot_trends.R"))

# Project-wide defaults (change once, applies to every map) ---------------------
map_crs <- 4326   # default projected CRS for your own data; adjust to your region

# font for maps
map_font <- "Calibri"

# limits for plots - examples that can be used regularly and consistently
limits_BPI <- c(0, 1)
limits_BPI_rescale   <- c(0, 100)

# BPI rescale priority classes
BPI_priority_classes <- c("Little/no", "Low", "Medium", "High", "Top")
BPI_priority_palette <- c("#f1eef6", "#d7b5d8", "#df65b0", "#dd1c77", "#980043")

# BPI target areas classes
BPI_target_classes <- c("Intervention and Impact Areas", "Impact Areas", "Intervention Areas (Surplus)", "Intervention Areas", "None")
BPI_target_palette <- c("#fb8072","#ffffb3", "#beaed4","#8dd3c7" ,"grey92")

# BPI impact target areas classes
BPI_impact_target_classes <- c("Intervention and Impact Areas", "Impact Areas", "Intervention Areas (Surplus)", "Intervention Areas", "None")
BPI_impact_target_palette <- c("grey92","#ffffb3", "grey92","grey92" ,"grey92")


# add the neighbouring boundaries which have been modified to 
# underlap the nigeria admin dataset

vect_countries <- vect(here::here("data", "processed", "neighbours_ne_modified.geojson"))
options(map.context = vect_countries)

theme_set(map_theme())
