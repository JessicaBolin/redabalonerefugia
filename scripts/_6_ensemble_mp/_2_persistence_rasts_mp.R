# Persistent refugia based on the persistence threshold used (50, 95) 
# SO, how persistent is refugia over X time period when we use a temporal threshold 
# (e.g., refugia conditions must be met over 50% of the time). 
# ENSEMBLED DEFINITIONS
# Jessica Bolin

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
rr <- emptyrast_100 

# Function ----------------------------------------------------------------

# area = 'gaviota'
# thresh = "lib"
# yr_range = 2070:2099
# what = "optperf"

alldefs_persist <- function(area, thresh, yr_range, what) {
  
  biglist <- rast(paste0(refugia_out_wd, "/_ens/_1_mean_refugia_rasts/",
                         what, "_", area, "_", thresh, ".nc"))
  names(biglist) <- 1990:2100
  
  sb_biglist <- biglist[[names(biglist) %in% yr_range]]
  sum_raster <- sum(sb_biglist)
  persistence_raster <- sum_raster / nlyr(sb_biglist) * 100
  names(persistence_raster) <- paste0(min(yr_range), "-", max(yr_range))
 # plot(persistence_raster, main = "% Persistence of Refugia Over Time")
  
  #values(persistence_raster) %>% mean(na.rm=T) #44.19444
  
  terra::writeCDF(persistence_raster, 
                  paste0(refugia_out_wd, "/_ens/_2_persistence_rasts/", 
                         what, "_", area, "_", thresh, "_",
                         min(yr_range), "-", max(yr_range), ".nc"), 
                  overwrite = T,
                  split = T)
  
}

# Function ----------------------------------------------------------------

tic(); for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("lib", "cons")) {
    for (h in c("alldefs", "thermal", "optperf")) {
      alldefs_persist(area = i, thresh = j, yr_range = 1990:2019, what = h)
      alldefs_persist(area = i, thresh = j, yr_range = 2020:2049, what = h)
      alldefs_persist(area = i, thresh = j, yr_range = 2070:2099, what = h)
    }
  }
}; toc() #5 sec

