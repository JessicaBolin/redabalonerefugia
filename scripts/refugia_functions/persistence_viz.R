# Viz persistence
# Jessica Bolin 

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")

# Statemap Function ----------------------------------------------------------------

thresh = 50
model = "ens"
area = "channel_islands"
yr_range = 2070:2099
def = "def3"
breaks = seq(0, 100, 20)

viz_persist <- function(thresh, 
                        model,
                        area,
                        def,
                        breaks = seq(0, 100, 20),
                        yr_range) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  listy <- list.files(paste0(refugia_out_wd, "/", def, "/_5_persistence_rasts/", model2),
                      full.names = T)
  listyy <- listy[grep(yr_range %>% min, listy)]
  listyyy <- listyy[grep(thresh, listyy)]
  
  year_rast <- rast(listyyy)
  r <- year_rast
  # Crop to area of interest
  #if (area == "state") { r <- crop(r, ext(-126, -116.5, 32.5, 42)) } 
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  if (area == "san_diego") { r <- r %>% crop(ext(-117.45, -117.1, 32.63, 32.9) ) } 
  
  year_rast <- r
  
  plot_title = paste0(def, " | Model: ", model2, " | ", 
                      yr_range %>% min, "-", yr_range %>% max, " | ", 
                      thresh, "%")
  
  pos = c("right", "top")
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
    tmap::tm_lines(lty= 4) +
    tm_shape(test[0]) +
    tm_lines(lwd = 1.5) 
  
  #t1
  
tmap_save(t1, 
            paste0(refugia_out_wd, "/", def, "/_6_persistence_viz/", model2, 
                   "/", area %>% tolower, "/_", 
                   yr_range %>% min, "-", yr_range %>% max, "_", 
                   thresh, "thresh_", "persistence.png"))
}



# State' ------------------------------------------------------------------


viz_persist_state <- function(thresh, 
                              model,
                              area = "state",
                              def, 
                              breaks = seq(0, 100, 20),
                              yr_range) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  listy <- list.files(paste0(refugia_out_wd, "/", def, "/_5_persistence_rasts/", model2),
                      full.names = T)
  listyy <- listy[grep(yr_range %>% min, listy)]
  listyyy <- listyy[grep(thresh, listyy)]
  
  year_rast <- rast(listyyy)
  r <- year_rast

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
      bg.color = "white") 
  
  #t1
  tmap_save(t1, 
            paste0(refugia_out_wd, "/", def, "/_6_persistence_viz/", model2, 
                   "/", area %>% tolower, "/_", 
                   yr_range %>% min, "-", yr_range %>% max, "_", 
                   thresh, "thresh_", "persistence.png"))
}
