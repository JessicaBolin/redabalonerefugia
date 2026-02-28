# Raster of cumulative stress per year 
# Author: Jessica Bolin
# Outputs: Stress rasters in "out/def1/_3_stress_rasts"

# Dependencies ------------------------------------------------------------

library(terra)
library(sf)
library(tmap)
library(tidyverse)

source("scripts/_helpers.R")
wd1 <- "/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_apr25_jb/"
ca <- st_read("shapefiles/processed/usa_contiguous.shp")
eez <- st_read("shapefiles/processed/westcoast_eez.shp")
tmap_options(show.messages = F)

# Replace NaN with NA 
replace_nan_with_na <- function(x) {
  ifelse(is.nan(x), NA, x)
}


# State raster function --------------------------------------------------------

 yr = 2020
 model = "gfdltv"

state_map_rast <- function(yr, model) {
  
  # Make map of STRESS per year
  r <- emptyrast_100
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  stress_df <- readRDS(paste0("out/def1/_2_total_stress/", 
                              model2, "_stress_metrics_cumulative_persiteyear.RDS")) 
  stress_df <- stress_df[stress_df$site %in% sites_100m,] #1571 sites (cells below 100m)
  stress_sb <- subset(stress_df, year == yr %>% as.character()) # Subset to year/time period of interest
  values(r)[stress_sb$cellID] <- stress_sb$totalstress_weighted # Overwrite values with values of stress for the year of interest
  values(r) <- replace_nan_with_na(values(r)) # Replace NaN values with NA
  #plot(r) # map of stress
  return(r)
}


# Run for loop ------------------------------------------------------------
# k = "ens"
# i = 1990

tic(); for (k in c("ens", "gfdltv", "hadtv", "ipsltv")) { 
  
  # Create empty raster with 80 years
  combined_raster <- rast(ncol = ncol(emptyrast), nrow = nrow(emptyrast), 
                          nlyr = length(1990:2100), 
                          extent = ext(emptyrast), 
                          crs = crs(emptyrast))
  
  for (i in c(1990:2100)) { # Get stress for each year, add to combined_raster
    stress_rast <- state_map_rast(yr = i, model = k)
    layer_num <- i - 1990 + 1  #rasterlayer number corresponds to year
    combined_raster[[layer_num]] <- stress_rast 
    names(combined_raster[[layer_num]]) <- as.character(i)
  }

  terra::writeCDF(combined_raster,  #Save output
           filename = paste0("out/def1/_3_stress_rasts/", k, "_stress.nc"), 
           varname = "stress", 
           unit = "˚C",
           split = T,
           overwrite = T)
  print(k)
  
}; toc() #43 seconds



# Test --------------------------------------------------------------------

rast(paste0("out/def1/_3_stress_rasts/ens_stress.nc"))[[1]] %>% plot
