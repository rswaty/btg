

# Notes ----
## LANDFIRE data GIS Processing
## downloads data; makes hex shapefile for leaflet map
## run this first
## code by Randy Swaty
## December 15, 2025

# Set up ----

## load packages

library(exactextractr)
library(janitor)
library(raster)
library(rlandfire)
library(sf)
library(terra)
library(tidyverse)


# load landscape name and shape

landscape_name <- "BTG tracks in LA and TX"

shp <- st_read("inputs/btg_la_tx.shp") %>% 
  st_transform(crs = 5070) %>%
  st_union() %>%
  st_sf()

vect(shp)
plot(shp)

# load conus-wide LANDFIRE attribute tables for joining later

bps_url <- "https://landfire.gov/sites/default/files/CSV/LF2016/LF16_BPS.csv" # will likely get warning, but it's OK
bps_conus_atts <- read.csv(bps_url)

evt_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_EVT.csv" # will likely get warning, but it's OK
evt_conus_atts <- read.csv(evt_url)

scl_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_SClass.csv"
scl_conus_atts <- read.csv(scl_url)


# non-accessible versions from LANDFIRE-note use versions from Sarah Hagen for maps and charts

evc_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_EVC.csv"
evc_conus_atts <- read.csv(evc_url)

evh_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_EVH.csv"
evh_conus_atts <- read.csv(evh_url)


# Download LANDFIRE data for Area of Interest (AoI), manage that data ----

aoi <- getAOI(shp)

products <-  c("200BPS", "250SCLASS", "250EVC", "250EVH", "250EVT")  
projection <- 5070  
resolution <- 30
email <- "rswaty@tnc.org" # REPLACE WITH YOUR E-MAIL ADDRESS PLEASE! 

# R specific arguments
save_file <- tempfile(fileext = ".zip")

# call API
ncal <- landfireAPIv2(
  products, 
  aoi, 
  projection, 
  resolution, 
  path = save_file,
  email = email)


# define the destination path
dest_file <- file.path("inputs", "landfire_data.zip")

# move and rename the file
file.rename(save_file, dest_file)

# create a temporary directory for unzipping
temp_dir <- tempfile()
dir.create(temp_dir)

# unzip the file into the temporary directory
unzip(dest_file, exdir = temp_dir)

# get the list of unzipped files
unzipped_files <- list.files(temp_dir, full.names = TRUE)

# rename each unzipped file to "landfire_data" with its full original extension
for (file in unzipped_files) {
  file_name <- basename(file)
  file_extension <- sub("^[^.]*", "", file_name)  # Extract the full extension
  new_file_path <- file.path("inputs", paste0("landfire_data", file_extension))
  file.rename(file, new_file_path)
}

# clean up the temporary directory
unlink(temp_dir, recursive = TRUE)


# Process datasets ----

# load in downloaded LANDFIRE tif
stacked_rasters <- rast("inputs/landfire_data.tif")

# "split" downloaded raster into separate layers
for(lyr in names(stacked_rasters)) assign(lyr, stacked_rasters[[lyr]])





## PARAMETERS & GUARDRAILS ------------------------------------------------------

acres_target <- 10000
m2_per_acre <- 4046.8564224

# Working CRS in meters / equal-area (CONUS)
crs_work <- 5070  # EPSG:5070 NAD83 / Conus Albers

# Guard against invalid geometries and ensure projected CRS for area
if (sf::st_is_longlat(shp) || sf::st_crs(shp)$epsg != crs_work) {
  shp <- st_transform(st_make_valid(shp), crs_work)
} else {
  shp <- st_make_valid(shp)
}

# Optional: area-weighted majority with explicit tie-breaking (smallest class code)
maj_weighted <- function(values, coverage_fractions) {
  if (length(values) == 0 || all(is.na(values))) return(NA_integer_)
  tab <- tapply(coverage_fractions, values, sum, na.rm = TRUE)
  winners <- names(tab)[tab == max(tab)]
  as.integer(min(as.numeric(winners)))
}
# Choose which function to use in exact_extract (either 'majority' or maj_weighted)
majority_fun <- 'majority'  # or set: majority_fun <- maj_weighted

# Helper: safely get a raster CRS; if missing, fall back to working CRS
safe_raster_crs <- function(r, fallback_crs) {
  cr <- try(sf::st_crs(r), silent = TRUE)
  if (inherits(cr, "try-error") || is.na(cr)) fallback_crs else cr
}

# Helper: transform hexes to raster CRS if needed
hex_for_raster <- function(hex_sf, r) {
  r_crs <- safe_raster_crs(r, sf::st_crs(hex_sf))
  if (!is.na(r_crs) && sf::st_crs(hex_sf) != r_crs) {
    sf::st_transform(hex_sf, r_crs)
  } else {
    hex_sf
  }
}

## HEX GRID CREATION (UNCLIPPED) -----------------------------------------------

# Compute hex side length from area (flat-topped hex)
A_m2 <- acres_target * m2_per_acre                    # target area in m^2
hex_side <- sqrt((2 * A_m2) / (3 * sqrt(3)))          # side length s (meters)

# Spacing for flat-topped hex grid (st_make_grid uses these for hex centers)
cellsize_x <- 1.5 * hex_side        # center-to-center in X
cellsize_y <- sqrt(3) * hex_side    # center-to-center in Y

# Build hex grid covering the bbox of shp (unclipped)
hex_grid <- st_make_grid(
  shp,
  cellsize = c(cellsize_x, cellsize_y),
  square = FALSE,        # hexagons
  what = "polygons"
) %>%
  st_sf(crs = st_crs(shp)) %>%
  mutate(index = dplyr::row_number())

# Keep only hexes that intersect shp (still polygonal, no clipping)
hex_grid_in <- hex_grid[lengths(st_intersects(hex_grid, shp)) > 0, ]

# Area of full hex (unclipped) for reference, in acres
hex_grid_in <- hex_grid_in %>%
  mutate(acres_full = as.numeric(st_area(geometry)) / m2_per_acre)

# Quick check: mean area in acres (full hexes)
mean_area_acres <- mean(hex_grid_in$acres_full, na.rm = TRUE)
cat(sprintf("Mean full hex area: %.1f acres\n", mean_area_acres))

# Optional plot
plot(st_geometry(hex_grid_in), col = NA, border = "gray40")
plot(st_geometry(shp), add = TRUE, border = "red", lwd = 2)

## EXTRACTION: ALIGN CRS PER RASTER & EXTRACT ----------------------------------

# Transform hexes for each raster CRS (guardrail)
hex_bps <- hex_for_raster(hex_grid_in, US_200BPS)
hex_evt <- hex_for_raster(hex_grid_in, US_250EVT)
hex_evc <- hex_for_raster(hex_grid_in, US_250EVC)
hex_evh <- hex_for_raster(hex_grid_in, US_250EVH)

# --- BpS majority per hex ---
bps_majority_hex <- exact_extract(
  US_200BPS,
  hex_bps,
  fun = majority_fun,
  append_cols = "index",
  progress = TRUE
) %>%
  left_join(
    dplyr::select(bps_conus_atts, VALUE, BPS_MODEL, BPS_NAME, FRI_ALLFIR),
    by = c('majority' = 'VALUE')
  ) %>%
  rename(bps_value = majority) %>%
  clean_names()

# --- EVT majority per hex ---
evt_majority_hex <- exact_extract(
  US_250EVT,
  hex_evt,
  fun = majority_fun,
  append_cols = "index",
  progress = TRUE
) %>%
  left_join(
    dplyr::select(evt_conus_atts, VALUE, EVT_NAME),
    by = c('majority' = 'VALUE')
  ) %>%
  rename(evt_value = majority) %>%
  clean_names()

# --- EVC majority per hex ---
evc_majority_hex <- exact_extract(
  US_250EVC,
  hex_evc,
  fun = majority_fun,
  append_cols = "index",
  progress = TRUE
) %>%
  left_join(
    dplyr::select(evc_conus_atts, VALUE, CLASSNAMES),
    by = c('majority' = 'VALUE')
  ) %>%
  rename(evc_value = majority, evc_classnames = CLASSNAMES) %>%
  clean_names()

# --- EVH majority per hex ---
evh_majority_hex <- exact_extract(
  US_250EVH,
  hex_evh,
  fun = majority_fun,
  append_cols = "index",
  progress = TRUE
) %>%
  left_join(
    dplyr::select(evh_conus_atts, VALUE, CLASSNAMES),
    by = c('majority' = 'VALUE')
  ) %>%
  rename(evh_value = majority, evh_classnames = CLASSNAMES) %>%
  clean_names()

## FINAL JOINS (NO REDUNDANT COLUMNS) ------------------------------------------

# Start from hex_grid_in (already has geometry + acres_full)
hexgrid_joined <- hex_grid_in %>%
  left_join(
    bps_majority_hex %>% select(index, bps_value, bps_model, bps_name, fri_allfir),
    by = "index"
  ) %>%
  left_join(
    evt_majority_hex %>% select(index, evt_value, evt_name),
    by = "index"
  ) %>%
  left_join(
    evc_majority_hex %>% select(index, evc_value, evc_classnames),
    by = "index"
  ) %>%
  left_join(
    evh_majority_hex %>% select(index, evh_value, evh_classnames),
    by = "index"
  )

# Optional: transform final hex layer back to working CRS (or original shp CRS)
hexgrid_joined <- st_transform(hexgrid_joined, st_crs(shp))



## WRITE OUTPUT (OPTIONAL) ------------------------------------------------------

# Write enriched hexes to a shapefile


# Write to a GeoPackage; specify a layer name explicitly
st_write(
  hexgrid_joined,
  "outputs/bps_evt_evc_evh_hexs.gpkg",
  layer = "bps_evt_evc_evh_hexs",   # any length, original names preserved
  delete_dsn = TRUE                  # remove existing file if present
)






