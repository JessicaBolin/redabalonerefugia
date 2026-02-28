# Viz persistence STV
# Jessica Bolin
# Output: .png files in out/def1/_8_persistence_figs_mp


# Dependencies ------------------------------------------------------------

persist_wd = "out/def1/_8_persistence_figs_mp"
source("scripts/_helpers.R")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")

# Statemap Function ----------------------------------------------------------------

# thresh = "lib"
# model = "ens"
# area = "sonoma"
# yr_range = 2020:2049
# breaks = seq(0, 100, 20)

viz_persist <- function(thresh, 
                        model,
                        area,
                        breaks = seq(0, 100, 20),
                        yr_range) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  year_rast <- rast(paste0(refugia_out_wd, "/def1/_7_persistence_rasts_mp/", model2, 
                           "/", area, "_", thresh, "thresh_", yr_range %>% min, "-", 
                           yr_range %>% max, ".nc"))
  
  r <- year_rast
  # Crop to area of interest
  if (area == "state") { r <- crop(r, ext(-126, -116.5, 32.5, 42)) } 
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  if (area == "san_diego") { r <- r %>% crop(ext(-117.45, -117.1, 32.63, 32.9) ) } 

  plot_title = paste0("Model: ", model2, " | ", 
                      yr_range %>% min, "-", yr_range %>% max, " | ", 
                      thresh, " threshold")

 
  breaks <- c(0, 20, 40, 60, 80, 100)
  
  t1 <- tm_shape(r) +
    tmap::tm_raster(col.scale = tmap::tm_scale_categorical(),
                    col = "white", 
                    col.legend = tmap::tm_legend_hide()) +     
    tm_graticules(ticks = T, lwd = 0.5, col = "grey50", labels.size = 1) +
    tmap::tm_shape(ca) +
    tmap::tm_polygons() +
    tm_shape(r) +
    tmap::tm_raster(col.scale = tmap::tm_scale_intervals(breaks = breaks,
      values = viridis::magma(length(breaks)-1)), 
      col.legend = tmap::tm_legend(title = "Persistence (%)",
                                   text.size = 1,
                                   frame = T,
                                   frame.lwd = 0.001,
                                   title.size = 1.1,
                                   bg.alpha = 0,
                                   width = 5,
                                   height = 8)) +
    tm_shape(ca) +
    tm_polygons(fill_alpha = 0.9) +
    tmap::tm_title(plot_title) +
    tm_scalebar(position = c("left", "bottom"), text.size = 0.7) +
    tmap::tm_layout(
      legend.outside = FALSE,
      #  legend.outside.position = "right",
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
    
 # t1
  tmap_save(t1, 
            paste0(persist_wd, "/", model2, "/", area, "/_", 
                   yr_range %>% min, "-", yr_range %>% max, "_", 
                   thresh, "thresh_", "persistence.png"))
}


# Run statemap function ---------------------------------------------------


# Triple nested for loop LET'S GOOOOOO #BadProgramming 
tic(); for (j in c("sonoma", "mendocino", "monterey", 
                   "channel_islands", "gaviota")) {
  for (k in c("ens")) { 
    for (l in c("lib", "cons")) {
      viz_persist(thresh = l, yr = 1990:2019, model = k, area = j)
      viz_persist(thresh = l, yr = 2020:2049, model = k, area = j)
      viz_persist(thresh = l, yr = 2070:2099, model = k, area = j)
      print(paste0("Done: Threshold ", l, " | Model: ", k, " | Area: ", j))
    }
  }
}; toc() #10 seconds for two thresholds, ens, state



# Check -------------------------------------------------------------------

refugia_out_wd
year_rast_q1 <- rast(paste0(refugia_out_wd, "/def1/_7_persistence_rasts_mp/ens/sonoma_libthresh_1990-2019.nc"))
plot(year_rast_q1)
year_rast_q2 <- rast(paste0(refugia_out_wd, "/def1/_7_persistence_rasts_mp/ens/mendocino_libthresh_1990-2019.nc"))
plot(year_rast_q2)

