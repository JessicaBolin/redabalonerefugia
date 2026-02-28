# Persistent refugia based on the persistence threshold used (50,  95) 
# SO, how persistent is refugia over X time period when we use a temporal threshold (e.g.,
# refugia conditions must be met over 95% of the time). 

# Author: Jessica Bolin
# Created: Jan 25
# Outputs: NetCDFs for each threshold, model and persistence time period combo in 
#"_3_persistence_rasts"

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
rr <- emptyrast_100 

# Function ----------------------------------------------------------------

# model = "ens"
# yr_range <- 1990:2019
# i = 1
# persist_thresh = 95
# def = "def3"

persist <- function(model, 
                    yr_range, 
                    persist_thresh,
                    def) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  fileys <- list.files(paste0(refugia_out_wd, "/", def, "/_3_refugia_rasts/"), full.names = T)
  fileyss <- fileys[grep(model2, fileys)]
  fileysss <- fileyss[grep(persist_thresh, fileyss)]

  biglist <- rast(fileysss)
  sb_biglist <- biglist[[names(biglist) %in% yr_range]]
  sum_raster <- sum(sb_biglist)
  #plot(sum_raster)
  persistence_raster <- sum_raster / nlyr(sb_biglist) * 100
  names(persistence_raster) <- paste0(min(yr_range), "-", max(yr_range))
   #plot(persistence_raster, main = "% Persistence of Refugia Over Time")
  
  terra::writeCDF(persistence_raster, 
                  paste0(refugia_out_wd, "/", def, "/_5_persistence_rasts/",
                         model2, "/_", persist_thresh, "thresh", "_",
                         min(yr_range), "-", max(yr_range), ".nc"), 
                  overwrite = T,
                  split = T)
  
}



# 
# # Run function ------------------------------------------------------------
# 
# test <- rast("out/def3/_5_persistence_rasts/ens/_95thresh_2020-2049.nc")
# plot(test); values(test) %>% unique %>% sum(na.rm=T)

 #test <- rast("out/def3/_5_persistence_rasts/ens/_95thresh_2070-2099.nc")
 #plot(test); values(test) %>% unique %>% sum(na.rm=T)

# test <- rast("out/def7/_5_persistence_rasts/ens/_95thresh_2020-2049.nc")
# plot(test); values(test) %>% unique %>% sum(na.rm=T)

# test <- rast("out/def7/_5_persistence_rasts/ens/_95thresh_2070-2099.nc")
# plot(test); values(test) %>% unique %>% sum(na.rm=T)

