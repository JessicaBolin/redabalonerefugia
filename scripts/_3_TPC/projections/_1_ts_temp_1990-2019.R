# Checked October 2025
# Read in temperature rasts and extract dataframe of time series of temperature
# for each day from 1990-2019 (30 year climatology) for all coastal cells (100m)
# This creates yearly dataframes FOR EACH INDIVIDUAL MODEL (i.e., NOT ENS)

# Auhtor: Jessica Bolin
# Created: Jan 2025
# Outputs: Yearly dataframe time series .RDS files in 
#   "out/def3/_0_calc_stress/time_series_extract"
# ETA: 30 min

# Dependencies ------------------------------------------------------------

library(terra)
library(tidyverse)
library(tictoc)

temp <- list.files("/Users/admin/Dropbox/postdoc/research/mer_roms_fields/bottom_depth_apr25_jb",
                   full.names = T)


# Cleaning ----------------------------------------------------------------

temp <- temp[grep("_temp", temp)]
yr_range <- 1990:2019 #define climatology 
temp <- temp[grep(paste(yr_range, collapse = "|"), temp)]

# # Remove 1995 to 2010 from each model since I will use ROMS historical
# for (i in 1:length(1990:2010)) {
# indice1 <- grep(paste0("ipsltv_", yr_range[i]), temp)
# indice2 <- grep(paste0("gfdltv_", yr_range[i]), temp)
# indice3 <- grep(paste0("hadtv_", yr_range[i]), temp)
# temp <- temp[-c(indice1, indice2, indice3)]
# }
# 
# # Now we have historical from 1990-2010, and will use scenarios from 2011- onwards
# zoom <- temp[grep("zoom_", temp)]
# zoomr <- rast(zoom)


# Function ----------------------------------------------------------------

 model = "gfdltv"
 i = 2

runme <- function(model) {
  
  # Read in zoom and model of interest and combine for 1995-2025
  proj <- temp[grep(model, temp)]
  projrr <- rast(proj)
  #projrr <- c(zoomr, projr)
  
  for (i in 1:length(yr_range)) { # for each year
    
   model2 <- model
    biglist <- list()
    testy <- time(projrr) %>% year %>% as.integer
    projrrr <- projrr[[grep(yr_range[i], testy)]] #this is just extracted temp
    
    if (!file.exists(paste0("out/def3/_0_calc_stress/time_series_extract/temp_", 
                            yr_range[i],
                            "_", model2, ".RDS"))) { 
    
    for (j in 1:nlyr(projrrr)) { #for each day
      
      test <- projrrr[[j]]
      df <- data.frame(cellID = cells(test),
                       lat = yFromCell(test, cells(test)),
                       lon = xFromCell(test, cells(test)),
                       date = time(test),
                       val = values(test, na.rm=T),
                       model = model2)
      names(df)[5] <- "val"
      biglist[[j]] <- df 
      
    } # for each day (j) end
    
    saveRDS(biglist, 
            paste0("out/def3/_0_calc_stress/time_series_extract/temp_", yr_range[i],
                   "_", model2, ".RDS"))
    print(yr_range[i])
    } else { }
  } # for each year (i) end
} # function end


# Run function -------------------------------------------------------------

tic(); runme("gfdltv"); toc() #7.5 min
tic(); runme("hadtv"); toc() #3.75 min
tic(); runme("ipsltv"); toc() #3.75 min




# Do same for ensemble ----------------------------------------------------

#i = 2011
for (i in c(2011:2019)) {
  
  emplist <- list()
  
  gfdl <- readRDS(paste0("out/def3/_0_calc_stress/time_series_extract/temp_", i, "_gfdltv.RDS"))
  had <- readRDS(paste0("out/def3/_0_calc_stress/time_series_extract/temp_", i, "_hadtv.RDS"))
  ipsl <- readRDS(paste0("out/def3/_0_calc_stress/time_series_extract/temp_", i, "_ipsltv.RDS"))
 
    for (j in 1:length(gfdl)) {
    
    sb_gfdl <- gfdl[[j]]
    sb_had <- had[[j]]
    sb_ipsl <- ipsl[[j]]
    
    ens_list <- list()
    
    for (k in 1:nrow(sb_gfdl)) {
      
    df <- data.frame(cellID = sb_gfdl$cellID[k],
                     lat = sb_gfdl$lat[k],
                     lon = sb_gfdl$lon[k],
                     date = sb_gfdl$date[k],
                     val = mean(sb_gfdl[k, "val"], sb_had[k, "val"], sb_ipsl[k, "val"]),
                     model = "ens")
    
    ens_list[[k]] <- df
    }
    
    total_day <- do.call("rbind", ens_list)
    emplist[[j]] <- total_day
    print(paste0(j, "/", length(gfdl)))
  }
  
  saveRDS(emplist, 
          paste0("out/def3/_0_calc_stress/time_series_extract/temp_", i, "_ens.RDS"))
   
}



