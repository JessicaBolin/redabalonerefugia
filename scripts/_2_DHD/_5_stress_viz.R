# Map analagous to MP WSN 2022 slide 37 (i.e., summed stress per year)
# State wide map of refugia - definition 2
# Author: Jessica Bolin
# Outputs: 
# (ii) .png image of stress

# ETA - 10 min


# Dependencies ------------------------------------------------------------

library(terra)
library(sf)
library(tmap)
library(tidyverse)
library(tictoc)

tmap_options(show.messages = F)

source("scripts/_helpers.R")
# where env rasters are stored
r <- rast("scripts/ROMS/empty_rast/empty_roms_cali_100m.nc")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
ca_names <- source("scripts/_cali_sf_placenames.R")
bathy <- sf::st_read("shapefiles/processed/cont_shelf_200m.shp")
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")
# Replace NaN with NA 
replace_nan_with_na <- function(x) {
  ifelse(is.nan(x), NA, x)
}

tmap::tmap_options(component.autoscale = FALSE)


# Find max value for map standardisation ----------------------------------

stress_wd <- "out/def2/_1_stress_ts_merged/"
# 
# tt <- readRDS(paste0(stress_wd, "def2_timeseries_dhds_45dayclim_ens_allyrs.RDS")) %>%
#   filter(site %in% sites_100m) %>% 
#   group_by(year, site) %>% 
#   summarise(dhd = sum(stress_degC_above_threshold)) %>% 
#   ungroup() %>% 
#   data.frame() %>% 
#   summarise(max(dhd)) #103.1532 degree days
# 
# tt
# readRDS(paste0(stress_wd, "def2_timeseries_dhds_45dayclim_gfdltv_allyrs.RDS")) %>%
#   filter(site %in% sites_100m) %>% 
#   group_by(year, site) %>% 
#   summarise(dhd = sum(stress_degC_above_threshold)) %>% 
#   ungroup() %>% 
#   data.frame() %>% 
#   summarise(max(dhd)) #125.2979 degree days
#   
# readRDS(paste0(stress_wd, "def2_timeseries_dhds_45dayclim_hadtv_allyrs.RDS")) %>%
#   filter(site %in% sites_100m) %>% 
#   group_by(year, site) %>% 
#   summarise(dhd = sum(stress_degC_above_threshold)) %>% 
#   ungroup() %>% 
#   data.frame() %>% 
#   summarise(max(dhd)) #116.9245 degree days
# 
# readRDS(paste0(stress_wd, "def2_timeseries_dhds_45dayclim_ipsltv_allyrs.RDS")) %>%
#   filter(site %in% sites_100m) %>% 
#   group_by(year, site) %>% 
#   summarise(dhd = sum(stress_degC_above_threshold)) %>% 
#   ungroup() %>% 
#   data.frame() %>% 
#   summarise(max(dhd)) #118.394 degree days


# State map per model ---------------------------------------------------------------

# yr = 2060
# model = "ens"
# area = "channel_islands"
# 
# r <- rast(paste0("out/def2/_2_stress_rasts/ens_stress.nc"))
# rr <- crop(r,so_ext)
# max(rr) #71
# rr <- crop(r, ext(-122.1, -121.75, 36.23, 36.65)) #monterey
# max(rr) #44 
# rr <- crop(r, fb_ext)
# max(rr) #46
# rr <- crop(r, channel_islands)
# max(rr) #43
# rr <- crop(r, ext(-120.5, -120, 34.35, 34.53)) 
# max(rr) #56
# rr <- crop(r, ext(-117.45, -117.1, 32.63, 32.9))
# max(rr) #51


state_map <- function(yr, model, area) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  r <- rast(paste0("out/def2/_2_stress_rasts/", model2, "_stress.nc"))
  
  # Crop to area of interest
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  if (area == "san_diego") { r <- r %>% crop(ext(-117.45, -117.1, 32.63, 32.9) ) } 
  
  # Define zlim
 if (model2 == "ens") {
   my_breaks <- seq(from = 0, to = 100, by = 10)
 } else { my_breaks <- seq(from = 0, to = 120, by = 10) }
  
  # Make map for each year!
  rr <- r[[names(r) %in% yr]]
  
  if (area == "mendocino") { widthy <- 6; heighty <- 25; yaxis <- 6}
  if (area == "sonoma") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "monterey") { widthy <- 4; heighty <- 30; yaxis <- 3}
  if (area == "channel_islands") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "gaviota") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "san_diego") { widthy <- 4; heighty <- 25; yaxis <- 3}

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
      limits = c(0, 71), 
      values = viridis::magma(255)),
      col.legend = tmap::tm_legend(title = "Stress (˚C)",
                                   text.size = 1,
                                   frame = TRUE,
                                   frame.lwd = 0.001,
                                   title.size = 1.1,
                                   bg.alpha = 0,
                                   width = widthy,
                                   height = heighty)) +
    tmap::tm_shape(ca) +
    tmap::tm_polygons(fill_alpha = 0.9) +
    tmap::tm_title(paste0("Def #1 ", model2, " ",  yr, " weighted temperature stress")) +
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

# tt
 #  quartz(); tt
  tmap_save(tt, 
            paste0("out/def2/_2_stress_viz/", model2, "/", 
                   area, "/_", yr, "_stress_def2.png"))
  
}
  

# Run function ------------------------------------------------------------

#i = 2020
tic(); for (l in c("mendocino", "sonoma", "monterey", 
                   "channel_islands", "gaviota", "san_diego")) {
  for (k in c("ens")) { # "gfdltv", "hadtv", "ipsltv")) { 
    for (i in c(1990:2100)) {
      state_map(i, model = k, area = l) 
      print(paste0(k, "_", i, "_", l))
    }
  }
}; toc() # 4 min 



# State -------------------------------------------------------------------

state_map_state <- function(yr, model, area = "state") {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  r <- rast(paste0("out/def2/_2_stress_rasts/", model2, "_stress.nc"))
  
  # Define zlim
  if (model2 == "ens") {
    my_breaks <- seq(from = 0, to = 100, by = 10)
  } else { my_breaks <- seq(from = 0, to = 120, by = 10) }
  
  # Make map for each year!
  rr <- r[[names(r) %in% yr]]
  
  widthy <- 3
  heighty <- 25
  yaxis <- 6
  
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
      col.legend = tmap::tm_legend(title = "Stress (˚C)",
                                   text.size = 1,
                                   frame = TRUE,
                                   frame.lwd = 0.001,
                                   title.size = 1.1,
                                   bg.alpha = 0,
                                   width = widthy,
                                   height = heighty)) +
    tmap::tm_shape(ca) +
    tmap::tm_polygons(fill_alpha = 0.9) +
    tmap::tm_title(paste0("Def #1 ", model2, " ",  yr, " weighted temperature stress")) +
    tmap::tm_scalebar(position = c("left", "bottom"),
                      text.size = 0.7) +
    tmap::tm_layout(
      legend.outside = TRUE,
      legend.outside.position = "right",
      bg.color = "white") 
  
  # tt
  #  quartz(); tt
  tmap_save(tt, 
            paste0("out/def2/_2_stress_viz/", model2, "/", 
                   area, "/_", yr, "_stress_def2.png"))
  
}

tic(); for (k in c("ens")) { #}, "gfdltv", "hadtv", "ipsltv")) { 
  for (i in c(1990:2100)) {
    state_map_state(yr = i, model = k)
    print(paste0(i, "_", k))
  }
}; toc() 



# No zlim -----------------------------------------------------------------


r <- rast(paste0("out/def2/_2_stress_rasts/ens_stress.nc"))
rr <- crop(r,so_ext)
max(rr) #71
rr <- crop(r, ext(-122.1, -121.75, 36.23, 36.65)) #monterey
max(rr) #44 
rr <- crop(r, fb_ext)
max(rr) #46
rr <- crop(r, channel_islands)
max(rr) #43
rr <- crop(r, ext(-120.5, -120, 34.35, 34.53)) 
max(rr) #56
rr <- crop(r, ext(-117.45, -117.1, 32.63, 32.9))
max(rr) #51



area = "channel_islands"
yr = 2030
model = "ens_nozlim"

state_map_nozlim <- function(yr, model, area) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  if (model2 == "ens_nozlim") {model2 = substr(model2, 1,3)}
  
  r <- rast(paste0("out/def2/_2_stress_rasts/", model2, "_stress.nc"))
  
  if (area == "monterey") { zzlim = 44 } 
  if (area == "sonoma") { zzlim = 71 } 
  if (area == "mendocino") { zzlim = 46 } 
  if (area == "channel_islands") { zzlim = 43 } 
  if (area == "gaviota") { zzlim =  56 } 
  if (area == "san_diego") { zzlim = 51  } 
  
  # Crop to area of interest
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  if (area == "san_diego") { r <- r %>% crop(ext(-117.45, -117.1, 32.63, 32.9) ) } 
  
  # Define zlim
  if (model2 == "ens") {
    my_breaks <- seq(from = 0, to = 100, by = 10)
  } else { my_breaks <- seq(from = 0, to = 120, by = 10) }
  
  # Make map for each year!
  rr <- r[[names(r) %in% yr]]
  
  if (area == "mendocino") { widthy <- 6; heighty <- 25; yaxis <- 6}
  if (area == "sonoma") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "monterey") { widthy <- 4; heighty <- 30; yaxis <- 3}
  if (area == "channel_islands") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "gaviota") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "san_diego") { widthy <- 4; heighty <- 25; yaxis <- 3}
  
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
      limits = c(0, zzlim), 
      values = viridis::magma(255)),
      col.legend = tmap::tm_legend(title = "Stress (˚C)",
                                   text.size = 1,
                                   frame = TRUE,
                                   frame.lwd = 0.001,
                                   title.size = 1.1,
                                   bg.alpha = 0,
                                   width = widthy,
                                   height = heighty)) +
    tmap::tm_shape(ca) +
    tmap::tm_polygons(fill_alpha = 0.9) +
    tmap::tm_title(paste0("Def #1 ", model2, " ",  yr, " weighted temperature stress")) +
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
  
  
  # tt
   # quartz(); tt
  tmap_save(tt, 
            paste0("out/def2/_2_stress_viz/", model, "/", 
                   area, "/_", yr, "_stress_def2.png"))
  
}

#i = 2020
tic(); for (l in c("mendocino", "sonoma", "monterey", 
                   "channel_islands", "gaviota", "san_diego")) {
  for (k in c("ens_nozlim")) { # "gfdltv", "hadtv", "ipsltv")) { 
    for (i in c(1990:2100)) {
      state_map_nozlim(i, model = k, area = l) 
      print(paste0(k, "_", i, "_", l))
    }
  }
}; toc() # 


