# Extract temps/pH/O2 per cell/site per day per year for each ESM (150m)

# Author: Jessica Bolin
# Created Sept 24 / Updated Nov 24 / Jan 25 / Apr 25

# Output: scripts/refugia_defs/out/ROMS/vars_per_site_day_year/
# Creates: dataframe of individual ESM variable for each grid cell for each day 
# This takes ~30 min for each ESM model from 1990 to 2100

# Dependencies ------------------------------------------------------------

library(terra)
library(purrr)
library(dplyr)
library(lubridate)
library(tictoc)

# wd for processed ROMS fields
wd <- "/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_apr25_jb" #100m
# out wd
outwd = "scripts/refugia_defs/out/ROMS/vars_per_site_day_year_100m/" #100m


# Cell indices ------------------------------------------------------------

# Create a raster for positive values and convert to polygons
tmpy <- rast(paste0("/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_apr25_jb/", "gfdltv_1990_temp.nc"))[[1]] # Example raster file - 100m
tmpy <- tmpy > 0 # Only positive values (i.e., not land or open ocean)
polygons <- as.polygons(tmpy) #create polygon encompassing coastal cells
#quartz()
plot(polygons) # Polygon of study area (cells below 150m)

# Get cell indices for cells within the polygon with positive values
cellys <- cells(tmpy, polygons) %>% 
  as.data.frame() %>% 
  dplyr::select(-"ID") %>% as.vector()
cellys <- as.numeric(cellys$cell)  


# Create df function ------------------------------------------------------

 # variab = "_temp"
 # yr = "2006"
 # model = "^zoom"

create_var_df <- function(variab, yr, model) {
  
  # Load raster stack for the year of interest
  fileys <- list.files(wd, full.names = TRUE, pattern = model)
  fileys <- fileys[grep(variab, fileys)]
  r <- rast(fileys[grep(yr, fileys)])
  
 model2 <- model 
  emplist <- list()
  
  for (i in 1:nlyr(r)) {
  
    rr <- r[[i]] # layer (day)
   #dataframe of lat/lon for each cell
    sites <- terra::xyFromCell(rr, cellys) %>% 
      as.data.frame() 
    #centre of each cell
    centroids <- paste0(round(sites$x, 3), "_", round(sites$y, 3)) 
    sitedf <- data.frame("cellID" = cellys, "site" = centroids) 
    sitedf$date <- time(rr)
    sitedf$year <- year(time(rr))
    sitedf$model <- model2
    # Extract temp for each site
   sitedf$var <- extract(rr, sitedf$cellID)
   sitedf$var <- sitedf$var[[1]]
   emplist[[i]] <- sitedf
    
  }

  # For each layer in the raster, apply the above function
  combined_results <- bind_rows(emplist)
  
  saveRDS(combined_results, 
          paste0(outwd, model2, "_", yr, variab, "_daily_100m_masked.RDS"))
  
} 


# Run function ------------------------------------------------------------


tic(); for (k in 1990:2100) { 
  create_var_df(yr = k, variab = "_temp", model = "hadtv")
  create_var_df(yr = k, variab = "_pH", model = "hadtv")
  create_var_df(yr = k, variab = "_oxygen", model = "hadtv")
  print(k)
}; toc() #25 min

for (k in 1990:2100) { 
  create_var_df(yr = k, variab = "_temp", model = "ipsltv")
  create_var_df(yr = k, variab = "_pH", model = "ipsltv")
  create_var_df(yr = k, variab = "_oxygen", model = "ipsltv")
  print(k)
}

for (k in 1990:2100) { 
  create_var_df(yr = k, variab = "_temp", model = "gfdltv")
  create_var_df(yr = k, variab = "_pH", model = "gfdltv")
  create_var_df(yr = k, variab = "_oxygen", model = "gfdltv")
  print(k)
}


