# Map analagous to MP WSN 2022 slide 37 (i.e., summed stress per year)
# State wide map of refugia - definition 2
# Author: Jessica Bolin
# Created: Sep 2024, updated Jan 25, Apr 25
# Outputs: 
# (ii) .png image of stress

# ETA - 10 min for all defs

# Dependencies ------------------------------------------------------------

library(terra)
library(sf)
library(tmap)
library(tidyverse)
library(tictoc)
library(furrr)    # Parallel version of purrr
library(future)   # Backend for parallelism

tmap_options(show.messages = F)
source("scripts/_helpers.R")
ca_names <- source("scripts/_cali_sf_placenames.R")

# Helper to replace NaN with NA
replace_nan_with_na <- function(x) {
  ifelse(is.nan(x), NA, x)
}

# Map function ------------------------------------------------------------


# yr = 2002
# model = "ens"
# def = "def6"
# extents = extents_list

state_map <- function(yr, model, area, def, extents) {
  
  # Temporarily suppress tmap messages
  old_opt <- options(tmap.messages = FALSE)
  on.exit(options(old_opt), add = TRUE)
  
  tmap::tmap_options(show.messages = FALSE)
  
  model2 <- if (model == "^zoom") "zoom" else model
  
  # Load shapefiles within each worker
  eez <- st_read("shapefiles/processed/westcoast_eez.shp", quiet = TRUE)
  ca <- st_read("shapefiles/processed/usa_contiguous.shp", quiet = TRUE)
  bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
  test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")
  
  r <- terra::rast(paste0(refugia_out_wd, "/", def, "/_2_percent_days_rasts/", 
                          model2, "_percentdays.nc"))
  
  # Crop
  if (area %in% names(extents)) {
    r <- terra::crop(r, terra::ext(extents[[area]]))
  }
  
  if (model2 == "ens") {
    my_breaks <- seq(0, 100, by = 10)
  }
  
  rr <- r[[names(r) %in% yr]]

  
  if (area == "mendocino") { widthy <- 6; heighty <- 25; yaxis <- 6}
  if (area == "sonoma") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "monterey") { widthy <- 4; heighty <- 30; yaxis <- 3}
  if (area == "channel_islands") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "gaviota") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "san_diego") { widthy <- 4; heighty <- 25; yaxis <- 3}

  # Map
  tt <- tm_shape(rr) +
    tmap::tm_raster(col.scale = tmap::tm_scale_continuous(),
                    col = "white",
                    col.legend = tmap::tm_legend_hide()) +
    tmap::tm_graticules(ticks = TRUE,
                        lwd = 0.5,
                        col = "grey50",
                        labels.size = 1,
                        n.y = yaxis) +
    tmap::tm_shape(ca) +
    tmap::tm_polygons() +
    tm_shape(rr) +
    tmap::tm_raster(col.scale = tmap::tm_scale_continuous(
      limits = c(0, 100), 
      values = viridis::magma(255)),
      col.legend = tmap::tm_legend(title = "Percent (%)",
                                   text.size = 1,
                                   frame = TRUE,
                                   frame.lwd = 0.001,
                                   title.size = 1.1,
                                   bg.alpha = 0,
                                   width = widthy,
                                   height = heighty)) +
    tmap::tm_shape(ca) +
    tmap::tm_polygons(fill_alpha = 0.9) +
    tmap::tm_title(paste0(def, " ", model2, " ",  yr, " % year refugia conditions met")) +
    tmap::tm_scalebar(position = c("left", "bottom"),
                      text.size = 0.7) +
    tmap::tm_layout(
      legend.outside = TRUE,
      legend.outside.position = "right",
      bg.color = "white") +
    tmap::tm_shape(bathy2[0]) +
    tmap::tm_lines(lty= "dashed") +
    tm_shape(test[0]) +
    tm_lines() +
    tm_shape(`Fort Bragg_sf`) +
    tm_text("id", size = 1, xmod = 1.3, ymod = 0) +
    tm_shape(Mendocino_sf) +
    tm_text("id", size = 1, xmod = 2.1,  ymod = 0.1) +
    tm_shape(Jenner_sf) +
    tm_text("id", size = 1, xmod = 1, ymod = 0) +
    tm_shape(Carmet_sf) +
    tm_text("id", size = 1, xmod = 1.7, ymod = 0) +
    tm_shape(Monterey_sf) +
    tm_text("id", size = 1, xmod = -0.1, ymod = -0.6) +
    tm_shape(`Big Sur_sf`) +
    tm_text("id", size = 1, xmod = 0.3, ymod = 0) +
    tm_shape(`Point Conception_sf`) +
    tm_text("id", size = 1, xmod = 1.1, ymod = 1.3) +
    tm_shape(Gaviota_sf) +
    tm_text("id", size = 1, xmod = 0, ymod = 0.3) +
    tm_shape(`La Jolla_sf`) +
    tm_text("id", size = 1, xmod = 1.5, ymod = 0)
  
  #tt
  
  out_path <- paste0(refugia_out_wd, "/", def, "/_2b_percent_days_viz/", 
                     model2, "/", area, "/_", yr, "_stress.png")
  tmap_save(tt, out_path)
  
}

extents_list <- list(
#  state = as.vector(ext(-126, -116.5, 32.5, 42)),
  monterey = as.vector(ext(-122.1, -121.75, 36.23, 36.65)), 
  sonoma = as.vector(ext(so_ext)), 
  channel_islands = as.vector(ext(channel_islands)), 
  mendocino = as.vector(ext(fb_ext)),
  gaviota = as.vector(ext(-120.5, -120, 34.35, 34.53)),
  san_diego = as.vector(ext(-117.45, -117.1, 32.63, 32.9))
)

# Add defs to parameter grid
defs <- paste0("def", 3:8)
#defs <- paste0("def", 3)

param_grid <- expand.grid(
  yr = 1990:2100,
  model = c("ens"),
  area = names(extents_list),
  def = defs,
  stringsAsFactors = FALSE
)

