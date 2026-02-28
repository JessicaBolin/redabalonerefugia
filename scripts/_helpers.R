# Helpers for all scripts

# Libraries ---------------------------------------------------------------

library(tidyverse)
library(lubridate)
library(dplyr)
library(tmap)
library(sf)
library(terra)
library(beepr)
library(purrr)
library(pracma) # Math package
library(progress) # Progress bar
library(tictoc)
library(rMR) # convert O2 to kPa

# Working directories -----------------------------------------------------

hist_roms_wd <- "out/ROMS/vars_per_site_day_year_100m"
refugia_out_wd <- "out"


# Empty raster ------------------------------------------------------------

emptyrast_100 <- rast("scripts/ROMS/empty_rast/empty_roms_cali_100m.nc")


# Subset cells to 100m ----------------------------------------------------

# Read in a dummy rast
dummy <- readRDS("out/ROMS/vars_per_site_day_year_100m/ens_1990_oxygen_daily_100m_masked.RDS")
dummy$site %>% unique %>% length #1571 sites
sites_100m <- dummy$site %>% unique #1571 sites
rm(dummy)


# California point names --------------------------------------------------

ca_names <- source("scripts/_cali_sf_placenames.R")

# Mendocino coast
fb_ext <- ext(-124, -123.7, 39.2, 39.5)
# tm_shape(fb_ext %>% rast) +
#   tm_raster() +
#   tm_shape(ca) +
#   tm_polygons() + 
#   tm_shape(shp = `Fort Bragg_sf`) +
#   tm_dots() + 
#   tm_shape(shp = Mendocino_sf) +
#   tm_dots() +
#   tm_shape(shp = Albion_sf) +
#   tm_dots()

# Sonoma coast
so_ext <- ext(-123.4, -123.01, 38.288, 38.514)
# tm_shape(so_ext %>% rast) +
#   tm_raster() +
#   tm_shape(ca) +
#   tm_polygons() + 
#   tm_shape(shp = `Bodega Bay_sf`) +
#   tm_dots()

# MOnterey
#mb_ext <- ext(-122.3, -121.5, 36.4, 37.1)
mb_ext <- ext(-122.3, -121.5, 36.23, 36.7)
#plot(mb_ext); maps::map("world", add =T)
# tm_shape(mb_ext %>% rast) +
#   tm_raster() +
#   tm_shape(ca) +
#   tm_polygons()

# Channel Islands
channel_islands <- ext(-120.5, -119.45, 33.8, 34.15)
#plot(channel_islands); maps::map("world", add = T)
# tm_shape(channel_islands %>% rast) +
#   tm_raster() +
#   tm_shape(ca) +
#   tm_polygons()

# Gaviota/Hollister Ranch
gaviota <- ext(-120.5, -120, 34.35, 34.55)
# tm_shape(gaviota %>% rast) +
#   tm_raster() +
#   tm_shape(ca) +
#   tm_polygons()



# Functions ---------------------------------------------------------------

# Replace NaN with NA 
replace_nan_with_na <- function(x) {
  ifelse(is.nan(x), NA, x)
}


refugiacolors <- function() {
  # Always define the palette explicitly
  custom_palette <- c("0" = "#5D3A9B",  # purple for 0
                      "1" = "#E66100")  # orange for 1
  assign("custom_palette", custom_palette, envir = globalenv())
}

# Convert mmol/m3 to mg/L (oxygen)
conv_O2_mg_per_L <- function(O2_mmol_per_m3, 
                             molarmass = 31.998) {
  tmp <- (O2_mmol_per_m3 * molarmass) / 1000
  return(tmp)
}
