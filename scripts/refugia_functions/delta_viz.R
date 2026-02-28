# Visualize delta change
# Jessica Bolin
# May 2025

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")


# Function ----------------------------------------------------------------

# area = "channel_islands"
# thresh = 50
# suffix = "mid_20702099-20202049"
# model = "ens"
# def = "def3"

delta_viz <- function(thresh, area, model, def, suffix) {
  
  r <- rast(paste0(refugia_out_wd , "/", def, "/_7_delta_rasts/", model, 
                    "/delta_rast_", thresh, suffix, ".nc"))
  
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  if (area == "san_diego") { r <- r %>% crop(ext(-117.45, -117.1, 32.63, 32.9) ) } 
  
  
  cropped <- r 
  
  plot_title = paste0("Model: ", model, " | ", suffix, " | ", 
                      thresh, " threshold")
  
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
    tmap::tm_title(plot_title) +
    tm_scalebar(position = c("left", "bottom"), text.size = 0.7) +
    tmap::tm_layout(
      legend.outside = FALSE,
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
  
#  quartz(); t1
  tmap_save(t1, 
            paste0(refugia_out_wd , "/", def, "/_8_delta_viz/", model, 
                   "/", area, "/", thresh, suffix, ".png"))
}




# State -------------------------------------------------------------------



delta_viz_state <- function(thresh, area = "state", def, model, suffix) {
  
  rr <- rast(paste0(refugia_out_wd , "/", def, "/_7_delta_rasts/", model, 
                    "/delta_rast_", thresh, suffix, ".nc"))
  
  cropped <- rr
  plot_title = paste0("Model: ", model, " | ", suffix, " | ", 
                      thresh, " threshold")
  
  vals <- c(global(cropped, "min", na.rm = TRUE)[[1]],
            global(cropped, "max", na.rm = TRUE)[[1]]) 
  max_abs <- max(abs(vals))  # symmetric around zero
  cols <- colorRampPalette(c("red", "white", "blue"))(100)
  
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
    tmap::tm_title(plot_title) +
    tm_scalebar(position = c("left", "bottom"), text.size = 0.7) +
    tmap::tm_layout(
      legend.outside = FALSE,
      bg.color = "white") 
  
  # t1
  tmap_save(t1, 
            paste0(refugia_out_wd , "/", def, "/_8_delta_viz/", model, 
                   "/", area, "/", thresh, suffix, ".png"))
}

