# Create raster of cumulative DHDs for each year and ESM
# Jessica Bolin
# Outputs .nc rasters in out/def2/_2_stress_rasts
# ETA: 3 min

# Dependencies ------------------------------------------------------------

library(terra)
library(sf)
library(tmap)
library(tidyverse)
library(tictoc)

source("scripts/_helpers.R")
# where env rasters are stored
r <- rast("scripts/ROMS/empty_rast/empty_roms_cali_100m.nc")

# Replace NaN with NA 
replace_nan_with_na <- function(x) {
  ifelse(is.nan(x), NA, x)
}


# State raster per model ---------------------------------------------------------------
 
 # yr = 2024
 # model = "ens"

state_rast <- function(yr, model) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  # Stress data
  stress_df <- readRDS(paste0("out/def2/_1_stress_ts/", 
                              model2, "/stresstimeseries_dhds_45dayclim_", 
                              yr, ".RDS"))
  
  # Subset to year/time period of interest
  stress_sb <- subset(stress_df, year == yr %>% as.character())
  
  # Calculate cumulative DHDs per site for the year of interest
  cumul_dhd <- stress_sb %>%    # This is for all sites...
    group_by(site) %>% 
    mutate(dhd = sum(stress_degC_above_threshold)) %>% 
    ungroup() %>% 
    data.frame()
  
  # Overwrite values with values of stress for the year of interest
  values(r)[cumul_dhd$cellID] <- cumul_dhd$dhd
  values(r) <- replace_nan_with_na(values(r))   # Replace NaN values with NA
 #values(r, na.rm=T) %>% length #1571, good (means all cells are below 100m)
  # quartz(); plot(rr)
  return(r)
  
}


# Run function ------------------------------------------------------------

tic(); for (k in c("ens", "gfdltv", "hadtv", "ipsltv")) {
  
  # Create empty raster with 80 years
  combined_raster <- rast(ncol = ncol(emptyrast), nrow = nrow(emptyrast), 
                          nlyr = length(1990:2100), 
                          extent = ext(emptyrast), 
                          crs = crs(emptyrast))
  
  
  for (i in c(1990:2100)) { # Get stress for each year, add to combined_raster
    stress_rast <- state_rast(i, model = k) 
    layer_num <- i - 1990 + 1  #rasterlayer number corresponds to year
    combined_raster[[layer_num]] <- stress_rast 
    names(combined_raster[[layer_num]]) <- as.character(i)
   
  }
  
  terra::writeCDF(combined_raster, 
                  paste0("out/def2/_2_stress_rasts/", 
                         k, "_stress.nc"),
                  varname = "stress", 
                  unit = "˚C",
                  split = T,
                  overwrite = T)
  print(k)
  
}; toc() #2.5 min



# Test --------------------------------------------------------------------

rast(paste0("out/def2/_2_stress_rasts/ens_stress.nc"))[[1]] %>% plot
rast(paste0("out/def2/_2_stress_rasts/hadtv_stress.nc"))[[1]] %>% plot




