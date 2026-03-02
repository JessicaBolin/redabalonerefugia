# Delta viz
# Jessica Bolin
# ENSEMBLE. ETA = 50 sec

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")

# Function ----------------------------------------------------------------

#  suffix = "far_20702099-19902009"
#  thresh_perc = "lib"
#  area = "channel_islands"
#  what = "alldefs"

delta_viz <- function(thresh_perc, area, what, suffix) {
  
  rr <- rast(paste0(refugia_out_wd , "/_ens/_3_delta_rasts/", 
                    what, "_", area, "_", thresh_perc, "_", suffix, ".nc"))
  cropped <- rr
  vals <- c(global(cropped, "min", na.rm = TRUE)[[1]],
            global(cropped, "max", na.rm = TRUE)[[1]]) 
  max_abs <- max(abs(vals))  # symmetric around zero
  cols <- colorRampPalette(c("red", "white", "blue"))(100)
  pos = c("right", "top")
  
  t1 <- tm_shape(cropped) +
    tmap::tm_raster(col.scale = tmap::tm_scale_categorical(),
                    col = "white", 
                    col.legend = tmap::tm_legend_hide()) +      
    tm_graticules(ticks = T, lwd = 0.5, col = "grey50", labels.size = 1) +
    tmap::tm_shape(ca) +
    tmap::tm_polygons() +
    tm_shape(cropped) +
    tmap::tm_raster(col.scale = tmap::tm_scale_continuous(values = "RdBu",
                                                          midpoint = 0,
                                                          limits = c(-100, 100)), 
                    col.legend = tmap::tm_legend(title = "Delta (%)",
                                                 text.size = 1,
                                                 frame = T,
                                                 frame.lwd = 0.001,
                                                 title.size = 1.1,
                                                 bg.alpha = 0,
                                                 width = 5,
                                                 height = 8,
                                                 reverse = T)) +
    tm_shape(ca) +
    tm_polygons(fill_alpha = 0.9) +
    tm_scalebar(position = c("left", "bottom"), text.size = 0.7) +
    tmap::tm_layout(
      legend.outside = FALSE,
      bg.color = "white") +
    tmap::tm_shape(bathy2[0]) +
    tmap::tm_lines(lty= 4) +
    tm_shape(test[0]) +
    tm_lines(lwd = 1.5) 
  
  tmap_save(t1, 
            paste0(refugia_out_wd, "/_ens/_6_delta_viz/", what, "_",
                   area, "_", thresh_perc, "_", suffix, ".png") )
}


# Run function ------------------------------------------------------------

tic(); for (j in c("monterey", "channel_islands", "sonoma", "mendocino",
                   "gaviota")) {
  for (l in c("lib", "cons")) {
    for (m in c("alldefs", "thermal", "optperf")) {
      delta_viz(area = j, thresh_perc = l, what = m, suffix = "far_20702099-19902019")
      delta_viz(area = j, thresh_perc = l, what = m, suffix = "near_20202049-19902019") 
    }
  }
}; toc(); pushoverr::pushover("slay queen") #152 sec

rm(list = ls(all.names = TRUE)) 
gc() 

