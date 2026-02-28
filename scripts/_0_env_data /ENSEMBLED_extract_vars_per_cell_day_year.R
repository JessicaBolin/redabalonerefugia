# Ensemble env conditions for each cell across the 3 models, and extract.
# pH, temp and O2; all cells 100m and shallower

# Updated: April 2025; checked October 2025
# Author: Jessica Bolin

# Output: scripts/refugia_defs/out/ROMS/vars_per_site_day_year/
# Creates: dataframe of ensembled variable for each grid cell for each day 

# Dependencies ------------------------------------------------------------

library(terra)
library(purrr)
library(dplyr)
library(lubridate)

# wd for processed ROMS fields
romsfields <- "/Users/admin/Dropbox/postdoc/research/mer_roms_fields/"
wd <- paste0(romsfields, "bottom_depth_apr25_jb") #100 m directory
# out wd
outwd = "out/ROMS/vars_per_site_day_year_100m/" 

# Cell indices ------------------------------------------------------------

# Create a raster for positive values and convert to polygons
tmpy <- rast(paste0(romsfields, "/bottom_depth_apr25_jb/gfdltv_1990_temp.nc"))[[1]] # Example raster file (100m - checked Oct25)
tmpy <- tmpy > 0 # Only positive values (i.e., not land or open ocean)
polygons <- as.polygons(tmpy) #create polygon encompassing coastal cells 

# Get cell indices for cells with positive values
cellys <- cells(tmpy, polygons) %>% 
  as.data.frame() %>% 
  dplyr::select(-"ID") %>% as.vector()

cellys <- as.numeric(cellys$cell)  
fileys <- list.files(wd, full.names = TRUE)
fileys <- fileys[-grep("/zoom", fileys)]


# Function ----------------------------------------------------------------

#yr = 2002
#var = "_temp"

run_me <- function(yr, var) {

# Read in rasts for the three models 
tmp <- fileys[grep(yr, fileys)]
tmp2 <- tmp[grep(var, tmp)]
r <- rast(tmp2)

# Get the mean for each day 
emplist <- list()
for (i in 1:length(unique(time(r)))) {
  dayrast <- unique(time(r))[i]
  rr <- r[[time(r)==dayrast]]
  ens <- mean(rr)
  emplist[[i]] <- ens
}

fullrast <- rast(emplist)
time(fullrast) <- unique(time(r))

# Extract ensembled values for each day 
emplist <- list()

for (i in 1:nlyr(fullrast)) {
  
  rr <- fullrast[[i]] # layer (day)
  #dataframe of lat/lon for each cell
  sites <- terra::xyFromCell(rr, cellys) %>% 
    as.data.frame() 
  #centre of each cell
  centroids <- paste0(round(sites$x, 3), "_", round(sites$y, 3)) 
  sitedf <- data.frame("cellID" = cellys, "site" = centroids) 
  sitedf$date <- time(rr)
  sitedf$year <- year(time(rr))
  head(sitedf)
  sitedf$model <- "ens"
  # Extract temp for each site
  sitedf$var <- extract(rr, sitedf$cellID)
  sitedf$var <- sitedf$var[[1]]
  emplist[[i]] <- sitedf
  
}

# For each layer in the raster, apply the above function
combined_results <- bind_rows(emplist)

saveRDS(combined_results, 
        paste0(outwd, "ens_", yr, var, "_daily_100m_masked.RDS"))

} 


# Run function ------------------------------------------------------------

tic(); for (k in 1990:2100) { 
  run_me(yr = k, var = "_temp")
  run_me(yr = k, var = "_pH")
  run_me(yr = k, var = "_oxygen")
  print(k)
}; toc() #1 hour

