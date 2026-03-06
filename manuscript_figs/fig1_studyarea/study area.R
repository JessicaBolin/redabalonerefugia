library(terra)

source("scripts/_helpers.R")
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
rr <- rast("/Users/admin/Desktop/gebco_2025_sub_ice_topo/GEBCO_2025_sub_ice.nc")
eez <- st_read("/Users/admin/Documents/GitHub/savingabalone/shapefiles/processed/westcoast_eez.shp")
co <- st_read("/Users/admin/Documents/GitHub/savingabalone/shapefiles/processed/cont_shelf_200m.shp")
co50 <- st_read("/Users/admin/Documents/GitHub/savingabalone/shapefiles/processed/cont_shelf_50m.shp")
rr


channel <- crop(rr, channel_islands + 0.1)
plot(channel, range = c(-2300, 0), col = viridis::mako(255))
plot(ca, add = T, col = "grey", fill = T)
plot(co, add =T, col = "black", lwd = 2)
plot(co50, add =T, col = "black", lty= "dotted", lwd = 2)
plot(ca, add = T, col = "grey", fill = T)

gaviota <- crop(rr, gaviota + 0.1)
plot(gaviota, range = c(-2300, 0), col = viridis::mako(255))
plot(ca, add = T, col = "grey", fill = T)
plot(co, add =T, col = "black", lwd = 2)
plot(co50, add =T, col = "black", lty= "dotted", lwd = 2)

mont <- crop(rr, c(-122.15, -121.6, 36.23, 36.7))
plot(mont, range = c(-2300, 0), col = viridis::mako(255))
plot(ca, add = T, col = "grey", fill = T)
plot(co, add =T, col = "black", lwd = 2)
plot(co50, add =T, col = "black", lty= "dotted", lwd = 2)
plot(ca, add = T, col = "grey", fill = T)

son <- crop(rr, so_ext)
plot(son, range = c(-2300, 0), col = viridis::mako(255))
plot(ca, add = T, col = "grey", fill = T)
plot(co, add =T, col = "black", lwd = 2)
plot(co50, add =T, col = "black", lty= "dotted", lwd = 2)

#plot(eez, add = T, col = NA)

mend <- crop(rr, fb_ext)
plot(mend, range = c(-2300, 0), col = viridis::mako(255))
plot(ca, add = T, fill = T, col = "grey")
plot(co, add =T, col = "black", lwd = 2)
plot(co50, add =T, col = "black", lty= "dotted", lwd = 2)
