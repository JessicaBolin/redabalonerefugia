# Map analagous to MP WSN 2022 slide 37
# Open raster that has same cellIDs as in df
# Jessica Bolin
# Outputs: stress figure


# Dependencies ------------------------------------------------------------

library(terra)
library(sf)
library(tmap)
library(tidyverse)

source("scripts/_helpers.R")
wd1 <- "/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_apr25_jb/"
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")

bathy <- sf::st_read("shapefiles/processed/cont_shelf_200m.shp")
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")

tmap::tmap_options(component.autoscale = FALSE)
tmap_options(show.messages = F)



# Find max value for map standardisation ----------------------------------

stress_wd <- "out/def1/_2_total_stress/"

readRDS(paste0(stress_wd, "ens_stress_metrics_cumulative_persiteyear.RDS")) %>%
  filter(site %in% sites_100m) %>% 
  summarise(max(totalstress_weighted)) #31.4
readRDS(paste0(stress_wd, "gfdltv_stress_metrics_cumulative_persiteyear.RDS")) %>%
  filter(site %in% sites_100m) %>% 
  summarise(max(totalstress_weighted)) #38.94
readRDS(paste0(stress_wd, "hadtv_stress_metrics_cumulative_persiteyear.RDS")) %>%
  filter(site %in% sites_100m) %>% 
  summarise(max(totalstress_weighted)) #38.59
readRDS(paste0(stress_wd, "ipsltv_stress_metrics_cumulative_persiteyear.RDS")) %>%
  filter(site %in% sites_100m) %>% 
  summarise(max(totalstress_weighted)) #39.4


# Function -----------------------------------------------------------------

# model = "ens"
# area = "state"
# yr = "2030"

state_map_fig <- function(model, area, yr) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  # if (file.exists(paste0("out/def1/_3_stress_viz/", model2, "/", 
  #        area %>% tolower(), "/_", yr, "_stress_def1.png"))) {
  # } else {
  
  r <- rast(paste0("out/def1/_3_stress_rasts/", model2, "_stress.nc"))
  
  # Crop to area of interest
  if (area == "state") { r <- crop(r, ext(-126, -116.5, 32.5, 42)) } 
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  if (area == "san_diego") { r <- r %>% crop(ext(-117.45, -117.1, 32.63, 32.9) ) } 
  
  # Define zlim
  if (model2 == "ens") {
    my_breaks <- seq(from = 0, to = 32, by = 4) # comes from above readRDS()
  } else { my_breaks <- seq(from = 0, to = 40, by = 4) }

  # Make map for each year!
  rr <- r[[names(r) %in% yr]]
  
  if (area == "mendocino") { widthy <- 6; heighty <- 25; yaxis <- 6}
  if (area == "sonoma") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "monterey") { widthy <- 4; heighty <- 30; yaxis <- 3}
  if (area == "channel_islands") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "gaviota") { widthy <- 4; heighty <- 20; yaxis <- 3}
  if (area == "san_diego") { widthy <- 4; heighty <- 25; yaxis <- 3}

  rr_clamped <- terra::clamp(rr, lower = 0, upper = 32)
  
  tt <- tmap::tm_shape(rr_clamped) +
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
    tmap::tm_shape(rr_clamped) +
    tmap::tm_raster(col.scale = tmap::tm_scale_continuous(
      limits = c(0, 32), 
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

  #tt
  # State gets own map
  tmap_save(tt, 
            paste0("out/def1/_3_stress_viz/", model2, "/", 
                   area %>% tolower(), "/_", yr, "_stress_def1.png"))
 # }
}

# Run function ------------------------------------------------------------

tic(); for (l in c("mendocino", "sonoma", "monterey", 
                   "channel_islands", "gaviota")) {
  for (k in c("ens")) { #}, "gfdltv", "hadtv", "ipsltv")) { 
    for (i in c(1990:2100)) {
      state_map_fig(yr = i, model = k, area = l)
      print(paste0(i, "_", k, "_", l))
    }
  }
}; toc() # 20 minutes for six areas just for ensemble



# State only --------------------------------------------------------------


state_map_fig <- function(model, area, yr) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  r <- rast(paste0("out/def1/_3_stress_rasts/", model2, "_stress.nc"))
  
  # Make map for each year!
  rr <- r[[names(r) %in% yr]]
  
  widthy <- 3
  heighty <- 25
  yaxis <- 6
  
  rr_clamped <- terra::clamp(rr, lower = 0, upper = 32)
  
  tt <- tmap::tm_shape(rr_clamped) +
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
    tmap::tm_shape(rr_clamped) +
    tmap::tm_raster(col.scale = tmap::tm_scale_continuous(
      limits = c(0, 32), 
      values = viridis::magma(255)),
      col.legend = tmap::tm_legend(title = "Stress (˚C)",
                                   text.size = 1,
                                   frame = TRUE,
                                   frame.lwd = 0.001,
                                   title.size =0.9,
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
  
  # State gets own map
  tmap_save(tt, 
            paste0("out/def1/_3_stress_viz/", model2, "/", 
                   area %>% tolower(), "/_", yr, "_stress_def1.png"))
  
}

tic(); for (k in c("ens")) { 
    for (i in c(1990:2100)) {
      state_map_fig(yr = i, model = k, area = "state")
      print(paste0(i, "_", k))
    }
  }; toc() 
