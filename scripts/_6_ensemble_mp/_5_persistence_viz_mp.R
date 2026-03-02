# Persistence viz
# Jessica Bolin
# May 2025
# ENSEMBLE ETA: 40 SEC for ens 

# Dependencies ------------------------------------------------------------
#devtools::load_all("tmap_3.3") #if i want to explicitly use tmap version 3.3 (to avoid v4 issues)

source("scripts/_helpers.R")
tmap_options(show.messages = F)
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
bathy2 <- sf::st_read("shapefiles/processed/cont_shelf_50m.shp")
test <- sf::st_read("shapefiles/processed/ca_stateboundary_tigris.shp")

# Function ----------------------------------------------------------------

# thresh_perc = 50
# model = "ens"
# area = "channel_islands"
# yr_range = 2070:2099
# what = "_all_defs"
# breaks = seq(0, 100, 20)


area = "sonoma"
what = "alldefs"
persist_thresh = "lib"
yr_range = 2020:2049

viz_persist <- function(area, thresh, what, yr_range) {
  
  listy <- list.files(paste0(refugia_out_wd, "/_ens/_2_persistence_rasts/"),
                      full.names = T)
  listyy <- listy[grep(yr_range %>% min, listy)]
  listyyy <- listyy[grep(thresh, listyy)]
  listyyyy <- listyyy[grep(paste0(area, "_"), listyyy)]
  listyyyy <- listyyyy[grep(paste0(what, "_"), listyyyy)]
  r <- rast(listyyyy)
  
  pos = c("right", "top")
  breaks <- c(0, 20, 40, 60, 80, 100)
  
#plot(r)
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
    tm_scalebar(position = c("left", "bottom"), text.size = 0.7) +
    tmap::tm_layout(
      legend.outside = FALSE,
      #  legend.outside.position = "right",
      bg.color = "white") +
    tmap::tm_shape(bathy2[0]) +
    tmap::tm_lines(lty= 4) +
    tm_shape(test[0]) +
    tm_lines(lwd = 1.5) 
  

 # t1
  tmap_save(t1, 
            paste0(refugia_out_wd, "/_ens/_5_persistence_viz/", what, 
                   "_", area, "_", thresh, "_",  yr_range %>% min, "-", yr_range %>% max, "_.png"))
}



# Run function ------------------------------------------------------------


tic(); for (j in c("sonoma", "mendocino", "monterey", "channel_islands", "gaviota")) {
    for (l in c("lib", "cons")) {
      for (m in c("alldefs", "thermal", "optperf")) {
        viz_persist(thresh = l, yr_range = 1990:2019, area = j, what = m)
        viz_persist(thresh = l, yr_range = 2020:2049, area = j, what = m)
        viz_persist(thresh = l, yr_range = 2070:2099, area = j, what = m)
        print(paste0("Done: ", m, " | Threshold ", l, " | Area: ", j))
      
    } 
  }
}; toc(); pushoverr::pushover(message = "BACK TO WORK") # 40 seconds 

rm(list = ls(all.names = TRUE)) 
gc() 
