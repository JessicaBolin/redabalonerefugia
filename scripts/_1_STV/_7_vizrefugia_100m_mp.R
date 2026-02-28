# Vizusalise refugia (0/1) Definition 1 STV
# Author: Jessica Bolin
# Outputs: .pngs and rasters of refugia in
# out/def1/_5_refugia_figs_mp and
# out/def1/_4_refugia_rasts_mp

# Dependencies ------------------------------------------------------------

input_rasts = "out/def1/_4_refugia_rasts_mp"
source("scripts/_helpers.R")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
tmap_options(show.messages = F)

tmp <- readRDS(paste0(refugia_out_wd, "/def1/_2_total_stress/ens_stress_metrics_cumulative_persiteyear.RDS")) %>% 
  filter(site %in% sites_100m) 

bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")

# Statemap Function ----------------------------------------------------------------

i = 1
model = "ens"
thresh =  "lib"
area = "channel_islands"

viz_refugia <- function(model,
                        area,
                        thresh) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
    
    # Read in ensembled thresh raster
    year_rast <- rast(paste0("out/def1/_4_refugia_rasts_mp/", area, "_", thresh, 
                             "_", model2, "_allyrs.nc"))
    r <- year_rast

      #plot(r)
    
    if (area == "monterey" & thresh == "lib") {
      refugiathresh <- 13.54 
    } else if (area == "monterey" & thresh == "cons") {
      refugiathresh <- 13.54/2
    } else if (area == "sonoma" & thresh == "lib") {
      refugiathresh <- 11.73
    } else if (area == "sonoma" & thresh == "cons") {
      refugiathresh <- 11.73/2
    } else if (area == "mendocino" & thresh == "lib") {
      refugiathresh <- 15.55
    } else if (area == "mendocino" & thresh == "cons") {
      refugiathresh <- 15.55/2
    } else if (area == "channel_islands" & thresh == "lib") {
      refugiathresh <- 10.55
    } else if (area == "channel_islands" & thresh == "cons") {
      refugiathresh <- 10.55/2
    } else if (area == "gaviota" & thresh == "lib") {
      refugiathresh <- 13.96
    } else if (area == "gaviota" & thresh == "cons") {
      refugiathresh <- 13.96/2
    }
    
    # Define color palette
    m <- c(0, refugiathresh/100, 0,  # numbers from 0-0.95 get 0 (no refugia)
           refugiathresh/100, 100000, 1)  # numbers from 0.95 to infinity get 1 (refugia)
    rclmat <- matrix(m, ncol = 3, byrow = T) # turn the above into matrix
    binary_r <- classify(year_rast, rclmat) # Assign color palette
    unique_vals <- unique(values(year_rast, na.rm=T))
  #  refugiacolors(unique_vals) # Assigns 'custom_palette' to globalenv
    refugiacolors()
    
    yr <- names(year_rast)
    
    for (i in 1:nlyr(year_rast)) {
      
      plot_title = paste0(area, "_", yr[i], "_", thresh, "_threshold_", model2)
      
      t1 <- tm_shape(r[[i]]) +
        tmap::tm_raster(col.scale = tmap::tm_scale_categorical(),
                        col = "white",
                        col.legend = tmap::tm_legend_hide()) +      
        tm_graticules(ticks = T, lwd = 0.5, col = "grey50", labels.size = 1) +
        tmap::tm_shape(ca) +
        tmap::tm_polygons() +
        tm_shape(r[[i]]) +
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
        tmap::tm_title(paste0("Def #1 ", model2, " ",  yr[i], " refugia ", thresh, " thresh")) +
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
  
     
      #t1
      tmap_save(t1, 
                paste0(refugia_out_wd, "/def1/_5_refugia_figs_mp/", 
                       model2, "/", area, "/_", thresh, "_",
                       yr[i], ".png"))

  }
}

# Run function ------------------------------------------------------------

tic(); for (j in c("sonoma", "mendocino", "monterey", "channel_islands", "gaviota")) {
  for (k in c("ens")) { 
    viz_refugia(thresh = "lib", model = k, area = j); print(paste0("Done: ", j, " ", k))
    viz_refugia(thresh = "cons", model = k, area = j); print(paste0("Done: ", j, " ", k))
  }
}; toc() # 27 minutes for ens 


