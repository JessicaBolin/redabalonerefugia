# Ensembled refugia per year (for each ind model (gfdl had and ipsl))
# Using updated defs 1-2 as per MP meeting Aug 25
# Jessica Bolin

# Dependencies ------------------------------------------------------------

library(terra)
library(tidyverse)
library(furrr)
source("scripts/_helpers.R")


# All definitions - liberal ---------------------------------------------------------


# 1. read in rasters for all definitions - lib (all years)
# Subset to area (all)
# Ensemble each year
# Stack them and save as one file 
# Write to wd

# Def 1 and 2 are location dependent, other def rasts are not

dothething_lib <- function(area, modmod) {
 
  def3 <- rast(paste0("out/def3/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def4 <- rast(paste0("out/def4/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def5 <- rast(paste0("out/def5/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def6 <- rast(paste0("out/def6/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def7 <- rast(paste0("out/def7/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def8 <- rast(paste0("out/def8/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  
  def1 <- rast(paste0("out/def1/_4_refugia_rasts_mp/", area, "_lib_", modmod, "_allyrs.nc"))
  def2 <- rast(paste0("out/def2/_3_refugia_rasts_mp/", area, "_lib_", modmod, "_allyrs.nc"))
  
  defs <- list(def1, def2, def3, def4, def5, def6, def7, def8)
  
  if (area == "monterey") { defs <- lapply(defs, function(x) crop(x, ext(-122.1, -121.75, 36.23, 36.65))) }  
  if (area == "sonoma") { defs <- lapply(defs, function(x) crop(x, so_ext))  }
  if (area == "mendocino") { defs <- lapply(defs, function(x) crop(x, fb_ext))  }
  if (area == "channel_islands") { defs <- lapply(defs, function(x) crop(x, channel_islands)) }
  if (area == "gaviota") { defs <- lapply(defs, function(x) crop(x, ext(-120.5, -120, 34.35, 34.53))) }
  
  all_defs <- c(defs[[1]], defs[[2]], defs[[3]], defs[[4]], defs[[5]], defs[[6]],
                defs[[7]], defs[[8]])
  
  # group by year (layer names are years)
  years <- names(def3)
  # sum across rasters for each year, then divide by number of rasters
  mean_by_year <- lapply(years, function(y) {
    # extract this year's layer from each raster
    layers_y <- lapply(defs, function(r) r[[y]])
    r_y <- rast(layers_y)
    
    # sum and divide
    sum(r_y, na.rm = TRUE) / length(defs)
  })
  mean_by_year <- rast(mean_by_year)
  names(mean_by_year) <- years
  #plot(mean_by_year)
  writeCDF(mean_by_year, paste0("out/_ens/_1_mean_refugia_rasts/", modmod, "/alldefs_",
                                area, "_lib.nc"), overwrite = T)
}

for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("gfdltv", "hadtv", "ipsltv")) {
  dothething_lib(i, modmod = j)
    print(paste0(i, "_", j))
}
}

# Cons --------------------------------------------------------------------

dothething_cons <- function(area, modmod) {
  
  def3 <- rast(paste0("out/def3/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def4 <- rast(paste0("out/def4/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def5 <- rast(paste0("out/def5/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def6 <- rast(paste0("out/def6/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def7 <- rast(paste0("out/def7/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def8 <- rast(paste0("out/def8/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  
  # Channel Islands
  def1 <- rast(paste0("out/def1/_4_refugia_rasts_mp/", area, "_cons_", modmod, "_allyrs.nc"))
  def2 <- rast(paste0("out/def2/_3_refugia_rasts_mp/", area, "_cons_", modmod, "_allyrs.nc"))
  
  defs <- list(def1, def2, def3, def4, def5, def6, def7, def8)
  
  if (area == "monterey") { defs <- lapply(defs, function(x) crop(x, ext(-122.1, -121.75, 36.23, 36.65))) }  
  if (area == "sonoma") { defs <- lapply(defs, function(x) crop(x, so_ext))  }
  if (area == "mendocino") { defs <- lapply(defs, function(x) crop(x, fb_ext))  }
  if (area == "channel_islands") { defs <- lapply(defs, function(x) crop(x, channel_islands)) }
  if (area == "gaviota") { defs <- lapply(defs, function(x) crop(x, ext(-120.5, -120, 34.35, 34.53))) }
  
  all_defs <- c(defs[[1]], defs[[2]], defs[[3]], defs[[4]], defs[[5]], defs[[6]],
                defs[[7]], defs[[8]])
  
  # group by year (layer names are years)
  years <- names(def3)
  # sum across rasters for each year, then divide by number of rasters
  mean_by_year <- lapply(years, function(y) {
    # extract this year's layer from each raster
    layers_y <- lapply(defs, function(r) r[[y]])
    r_y <- rast(layers_y)
    
    # sum and divide
    sum(r_y, na.rm = TRUE) / length(defs)
  })
  mean_by_year <- rast(mean_by_year)
  names(mean_by_year) <- years
  writeCDF(mean_by_year, paste0("out/_ens/_1_mean_refugia_rasts/", modmod, "/alldefs_",
                                area, "_cons.nc"), overwrite = T)
}

for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("gfdltv", "hadtv", "ipsltv")) {
    dothething_cons(i, modmod = j) 
  }
} 
  
  


# Thermal definitions only ------------------------------------------------

# Defs 1,2,3,4,5,6,8 (i.e., not the hypoxia def)

### LIBERAL 

dothething_lib_thermal <- function(area, modmod) {
  
  def3 <- rast(paste0("out/def3/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def4 <- rast(paste0("out/def4/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def5 <- rast(paste0("out/def5/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def6 <- rast(paste0("out/def6/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def8 <- rast(paste0("out/def8/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  
  def1 <- rast(paste0("out/def1/_4_refugia_rasts_mp/", area, "_lib_", modmod, "_allyrs.nc"))
  def2 <- rast(paste0("out/def2/_3_refugia_rasts_mp/", area, "_lib_", modmod, "_allyrs.nc"))
  
  defs <- list(def1, def2, def3, def4, def5, def6, def8)
  
  if (area == "monterey") { defs <- lapply(defs, function(x) crop(x, ext(-122.1, -121.75, 36.23, 36.65))) }  
  if (area == "sonoma") { defs <- lapply(defs, function(x) crop(x, so_ext))  }
  if (area == "mendocino") { defs <- lapply(defs, function(x) crop(x, fb_ext))  }
  if (area == "channel_islands") { defs <- lapply(defs, function(x) crop(x, channel_islands)) }
  if (area == "gaviota") { defs <- lapply(defs, function(x) crop(x, ext(-120.5, -120, 34.35, 34.53))) }
  
  all_defs <- c(defs[[1]], defs[[2]], defs[[3]], defs[[4]], defs[[5]], defs[[6]], defs[[7]])
  
  # group by year (layer names are years)
  years <- names(def3)
  # sum across rasters for each year, then divide by number of rasters
  mean_by_year <- lapply(years, function(y) {
    # extract this year's layer from each raster
    layers_y <- lapply(defs, function(r) r[[y]])
    r_y <- rast(layers_y)
    
    # sum and divide
    sum(r_y, na.rm = TRUE) / length(defs)
  })
  mean_by_year <- rast(mean_by_year)
  names(mean_by_year) <- years
  #plot(mean_by_year)
  writeCDF(mean_by_year, paste0("out/_ens/_1_mean_refugia_rasts/", modmod, "/thermal_",
                                area, "_lib.nc"), overwrite = T)
}

for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("gfdltv", "hadtv", "ipsltv")) {
  dothething_lib_thermal(i, modmod = j) 
} }


#### CONS ####

dothething_cons_thermal <- function(area, modmod) {
  
  def3 <- rast(paste0("out/def3/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def4 <- rast(paste0("out/def4/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def5 <- rast(paste0("out/def5/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def6 <- rast(paste0("out/def6/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def8 <- rast(paste0("out/def8/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  
  def1 <- rast(paste0("out/def1/_4_refugia_rasts_mp/", area, "_cons_", modmod, "_allyrs.nc"))
  def2 <- rast(paste0("out/def2/_3_refugia_rasts_mp/", area, "_cons_", modmod, "_allyrs.nc"))
  
  defs <- list(def1, def2, def3, def4, def5, def6, def8)
  
  if (area == "monterey") { defs <- lapply(defs, function(x) crop(x, ext(-122.1, -121.75, 36.23, 36.65))) }  
  if (area == "sonoma") { defs <- lapply(defs, function(x) crop(x, so_ext))  }
  if (area == "mendocino") { defs <- lapply(defs, function(x) crop(x, fb_ext))  }
  if (area == "channel_islands") { defs <- lapply(defs, function(x) crop(x, channel_islands)) }
  if (area == "gaviota") { defs <- lapply(defs, function(x) crop(x, ext(-120.5, -120, 34.35, 34.53))) }
  
  all_defs <- c(defs[[1]], defs[[2]], defs[[3]], defs[[4]], defs[[5]], defs[[6]], defs[[7]])
  
  # group by year (layer names are years)
  years <- names(def3)
  # sum across rasters for each year, then divide by number of rasters
  mean_by_year <- lapply(years, function(y) {
    # extract this year's layer from each raster
    layers_y <- lapply(defs, function(r) r[[y]])
    r_y <- rast(layers_y)
    
    # sum and divide
    sum(r_y, na.rm = TRUE) / length(defs)
  })
  mean_by_year <- rast(mean_by_year)
  names(mean_by_year) <- years
  #plot(mean_by_year)
  writeCDF(mean_by_year, paste0("out/_ens/_1_mean_refugia_rasts/", modmod, "/thermal_",
                                area, "_cons.nc"), overwrite = T)
}

for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("gfdltv", "hadtv", "ipsltv")) {
  dothething_cons_thermal(i, modmod = j) 
} }



# Growth ------------------------------------------------------------------

#3,4,8

### LIBERAL 

dothething_lib_growth <- function(area, modmod) {
  
  def3 <- rast(paste0("out/def3/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def4 <- rast(paste0("out/def4/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  def8 <- rast(paste0("out/def8/_3_refugia_rasts/", modmod, "_50persistthresh_percentdays.nc"))
  
  defs <- list(def3, def4, def8)
  
  if (area == "monterey") { defs <- lapply(defs, function(x) crop(x, ext(-122.1, -121.75, 36.23, 36.65))) }  
  if (area == "sonoma") { defs <- lapply(defs, function(x) crop(x, so_ext))  }
  if (area == "mendocino") { defs <- lapply(defs, function(x) crop(x, fb_ext))  }
  if (area == "channel_islands") { defs <- lapply(defs, function(x) crop(x, channel_islands)) }
  if (area == "gaviota") { defs <- lapply(defs, function(x) crop(x, ext(-120.5, -120, 34.35, 34.53))) }
  
  all_defs <- c(defs[[1]], defs[[2]], defs[[3]])
  
  # group by year (layer names are years)
  years <- names(def3)
  # sum across rasters for each year, then divide by number of rasters
  mean_by_year <- lapply(years, function(y) {
    # extract this year's layer from each raster
    layers_y <- lapply(defs, function(r) r[[y]])
    r_y <- rast(layers_y)
    
    # sum and divide
    sum(r_y, na.rm = TRUE) / length(defs)
  })
  mean_by_year <- rast(mean_by_year)
  names(mean_by_year) <- years
  #plot(mean_by_year)
  writeCDF(mean_by_year, paste0("out/_ens/_1_mean_refugia_rasts/", modmod, "/optperf_",
                                area, "_lib.nc"), overwrite = T)
}

for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("gfdltv", "hadtv", "ipsltv")) {
  dothething_lib_growth(i, modmod = j) 
} }

## CONS

dothething_cons_growth <- function(area, modmod) {
  
  def3 <- rast(paste0("out/def3/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def4 <- rast(paste0("out/def4/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  def8 <- rast(paste0("out/def8/_3_refugia_rasts/", modmod, "_95persistthresh_percentdays.nc"))
  
  defs <- list(def3, def4, def8)
  
  if (area == "monterey") { defs <- lapply(defs, function(x) crop(x, ext(-122.1, -121.75, 36.23, 36.65))) }  
  if (area == "sonoma") { defs <- lapply(defs, function(x) crop(x, so_ext))  }
  if (area == "mendocino") { defs <- lapply(defs, function(x) crop(x, fb_ext))  }
  if (area == "channel_islands") { defs <- lapply(defs, function(x) crop(x, channel_islands)) }
  if (area == "gaviota") { defs <- lapply(defs, function(x) crop(x, ext(-120.5, -120, 34.35, 34.53))) }
  
  all_defs <- c(defs[[1]], defs[[2]], defs[[3]])
  
  # group by year (layer names are years)
  years <- names(def3)
  # sum across rasters for each year, then divide by number of rasters
  mean_by_year <- lapply(years, function(y) {
    # extract this year's layer from each raster
    layers_y <- lapply(defs, function(r) r[[y]])
    r_y <- rast(layers_y)
    
    # sum and divide
    sum(r_y, na.rm = TRUE) / length(defs)
  })
  mean_by_year <- rast(mean_by_year)
  names(mean_by_year) <- years
  #plot(mean_by_year)
  writeCDF(mean_by_year, paste0("out/_ens/_1_mean_refugia_rasts/", modmod, "/optperf_",
                                area, "_cons.nc"), overwrite = T)
}

for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("gfdltv", "hadtv", "ipsltv")) {
  dothething_cons_growth(i, modmod = j) 
  }
}


