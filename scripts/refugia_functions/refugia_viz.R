# Visualise refugia 
# Author: Jessica Bolin
# Created: October 2024, updated Jan 25
# Outputs: .png files of refugia (0/1) for each year in "scripts/refugia_defs/out/def4/_4_refugia_figs"

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
tmap::tmap_options(show.messages = F)
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")

# Statemap Function ----------------------------------------------------------------

thresh = 50
yr = 1990:2100
i = 79
model = "ens"
area = "state"
def = "def3"
i = 40

viz_refugia <- function(thresh, 
                        yr = 1990:2100,
                        model,
                        area,
                        def) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  listy <- list.files(paste0(refugia_out_wd, "/", def, "/_3_refugia_rasts/"),
                      full.names = T)
  listyy <- listy[grep(model2, listy)]
  listyyy <- listyy[grep(thresh, listyy)]
  
  
  year_rast <- rast(listyyy)
  r <- year_rast
  
  # Crop to area of interest
 # if (area == "state") { r <- crop(r, ext(-126, -116.5, 32.5, 42)) } 
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  if (area == "san_diego") { r <- r %>% crop(ext(-117.45, -117.1, 32.63, 32.9) ) } 
  
  year_rast <- r
  
  # Define color palette
  m <- c(0, thresh/100, 0,  # numbers from 0-0.95 get 0 (no refugia)
         thresh/100, 100000, 1)  # numbers from 0.95 to infinity get 1 (refugia)
  rclmat <- matrix(m, ncol = 3, byrow = T) # turn the above into matrix
  binary_r <- classify(year_rast, rclmat) # Assign color palette
  unique_vals <- unique(values(year_rast, na.rm=T))
  # refugiacolors(unique_vals) # Assigns 'custom_palette' to globalenv
  refugiacolors()
  
  yr <- names(year_rast)
  
  for (i in 1:nlyr(year_rast)) {
    
    plot_title = paste0(area, "_", yr[i], "_", thresh, "_threshold_", model2)
    
    
    tt <- tm_shape(year_rast[[i]]) +
      tmap::tm_raster(col.scale = tmap::tm_scale_categorical(),
                      col = "white",
                      col.legend = tmap::tm_legend_hide()) +      
      tm_graticules(ticks = T, lwd = 0.5, col = "grey50", labels.size = 1) +
      tmap::tm_shape(ca) +
      tmap::tm_polygons() +
      tm_shape(year_rast[[i]]) +
      tmap::tm_raster(col.scale = tmap::tm_scale_categorical(
        values = custom_palette),
        col.legend = tmap::tm_legend(title = "Refugia",
                                     text.size = 1,
                                     frame = T,
                                     frame.lwd = 0.001,
                                     title.size = 1.1,
                                     bg.alpha = 0,
                                     width = 5,
                                     height = 8)) +
      tm_shape(ca) +
      tm_polygons(fill_alpha = 0.9) +
      tmap::tm_title(paste0(def, " ", model2, " ",  yr[i], " refugia ", thresh, " thresh")) +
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
    
    # tt
    # plot(year_rast[[i]])
    
    tmap_save(tt, 
              paste0(refugia_out_wd, "/", def, "/_4_refugia_viz/", 
                     model2, "/", area, "/_", thresh, "thresh_",
                     yr[i], ".png"))
  }
} 






