# Data preparation: run manually (not from the chapters) -------------------------
# Read raw data, clean, reproject, simplify only if needed, and save light
# versions in data/processed/ for the chapters to read.

# library(sf); library(here); library(rmapshaper)
# source(here("R", "setup.R"))   # for map_crs
#
# regions <- st_read(here("data", "raw", "regions.gpkg")) |>
#   st_make_valid() |>
#   st_transform(map_crs)
#
# # Only if a layer has very detailed boundaries (topology-aware):
# # regions <- ms_simplify(regions, keep = 0.2, keep_shapes = TRUE)
#
# st_write(regions, here("data", "processed", "regions.gpkg"),
#          delete_dsn = TRUE)
#
# # Rasters: write GeoTIFFs, and read with terra::rast() in the chapters
# # (SpatRasters do not survive knitr's chunk cache).
