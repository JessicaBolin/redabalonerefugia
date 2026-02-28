# Create land mask from ROMS
# Jessica Bolin

# Dependencies ------------------------------------------------------------

library(ncdf4)
library(terra)
library(tidyverse)

wd = "/Users/admin/Dropbox/abalone_roms_data" #wd for raw Mer files
files <- list.files(paste0(wd), full.names = T)
files[1] #"Icon\r" hidden in my wd because of dropbox share icon. remove
files <- files[-1]

# Process -----------------------------------------------------------------

nc <- nc_open(files[1])
rlon <- ncdf4::ncvar_get(nc, varid = "lon") %>% range()
rlat <- ncdf4::ncvar_get(nc, varid = "lat") %>% range()
nc_close(nc) 
crs(r) <- "EPSG:4326"
ext(r) <- c(rlon, rlat)
res(r) #resolution is 0.03321678 0.03323263

plot(r[[1]]); maps::map("world", add =T) # WOO
# tempp <- crop(r[[1]], c(-124, -121, 36, 40))
# plot(tempp); maps::map("world", add =T)
# temppp <- crop(r[[1]], c(-121, -117, 32.5, 36))
# plot(temppp); maps::map("world", add =T)

masky <- r[["mask"]]
plot(masky)
maskyyy <- crop(masky, c(-121, -117, 32.5, 36))
plot(maskyyy); maps::map("world", add =T)

# Save --------------------------------------------------------------------

writeCDF(masky, "scripts/ROMS/mask/roms3km_bottom_aug24_mask.nc", overwrite = T)
