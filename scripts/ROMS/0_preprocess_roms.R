# For loop to create netCDFs of proper projection/extension/CRS/masked land
# Mer ROMS Hindcast (1988-2010)
# Mer ROMS Projections (1990-2100)
# Temp, pH, Oxygen
# Jessica Bolin
# August 2024, updated Jan 2025 (150m depth), Apr 25 (100m)


# Dependencies ------------------------------------------------------------

library(terra)
library(tidyverse)
library(raster)
library(ncdf4)
library(tictoc)

wd = "/Users/admin/Dropbox/abalone_roms_data" #wd for files
outwd = "/Users/admin/Dropbox/postdoc/research/mer_roms_fields/" #wd for output
masky <- rast("scripts/ROMS/mask/roms3km_bottom_aug24_mask.nc")

# Function ----------------------------------------------------------------

# Function to do this for each model
# model = "ipsltv"
# hadtv
# gfdltv
#i = 1

extract_vars <- function(model) {
  
  files <- list.files(paste0(wd), full.names = T, pattern = model)
  
  for (i in 1:length(files)) {
    
    # Open netCDF and extract lat/lon/time
    nc <- nc_open(files[i])
    lat <- ncvar_get(nc, "lat")
    lon <- ncvar_get(nc, "lon")
    rlon <- ncdf4::ncvar_get(nc, varid = "lon") %>% range()
    rlat <- ncdf4::ncvar_get(nc, varid = "lat") %>% range()
    tt <- ncdf4.helpers::nc.get.time.series(nc, v = "time", time.dim.name = "time")
    tt <- as.POSIXct(tt)
    tt <- as.Date(tt)
    nc_close(nc) 
  
    # Open raster and reproject, set extent
    r <- rast(files[i])
    crs(r) <- "EPSG:4326"
    ext(r) <- c(rlon, rlat)
    # Extract year from file name
    yr <- sub(".*_(\\d{4})\\.nc$", "\\1", files[i])
    # Mask out land
    r <- mask(r, masky, maskvalues = 0) #Land values are 0 in the files
    # Crop to Cali border
    r <- crop(r, ext(-126, -116.5, 32.5, 42))
    # Restrict to 100m bottom depth
    depth <- r[["depth"]]
    maskdepth <- depth < 100
    r <- mask(r, maskdepth, maskvalues = FALSE)
    #r[[2]] %>% values %>% na.omit %>% length #2184 3x3 km cells

   
        model2 <- model 
    
    
    # Write files to outdir 
    temp_file <- paste0(outwd, "bottom_depth_apr25_jb/", model2, "_", yr, "_temp.nc")
    pH_file <- paste0(outwd, "bottom_depth_apr25_jb/", model2, "_", yr, "_pH.nc")
    O2_file <- paste0(outwd, "bottom_depth_apr25_jb/", model2, "_", yr, "_oxygen.nc")
    
    # Skip if files already exist
    if (!file.exists(temp_file)) {
      temp <- r[[grep("temp", names(r))]]
      time(temp) <- tt
      writeCDF(temp, temp_file, overwrite = TRUE)
    } 
    
    if (!file.exists(pH_file)) {
      # pH
      pH <- r[[grep("pH", names(r))]]
      time(pH) <- tt
      terra::writeCDF(pH, pH_file, overwrite = TRUE)
    } 
    
    if (!file.exists(O2_file)) {
      # O2
      O2 <- r[[grep("oxygen", names(r))]]
      time(O2) <- tt
      terra::writeCDF(O2, O2_file, overwrite = TRUE)
    } 
    
  } #for loop
} # function 

tic(); extract_vars("hadtv"); toc() # ~8 min for individual 1990 to 2100 per model
extract_vars("ipsltv")
extract_vars("gfdltv")



# 100m depth
#quartz()
plot(rast("/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_apr25_jb/hadtv_2005_temp.nc")[[1]])
maps::map("world", add= T)
# 150m depth
plot(rast("/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_jan25_jb/hadtv_2005_temp.nc")[[1]])

