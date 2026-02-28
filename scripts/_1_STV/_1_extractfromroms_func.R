# Short term variability definition : definition 1
# Workflow for using Mer ROMS historical 
# Code adapted from M. Provost
# Author: Jessica Bolin
# Output: time series of temp stress for each day in a year at out/def1/_1_stress_ts

#NOTE. It takes ~6 minutes per model-year combination to run this = 8 hr per model. 

# Dependencies ------------------------------------------------------------

library(tidyverse) # Standard
library(pracma) # Math package
library(progress) # Progress bar

# weightings = c(0.1, 0.2, 0.4, 0.8) # weights for previous days
# window = 4 # 4 day moving window
# warmweight = 2 # weight warming X 2 (opposed to cooling)
# var = "temp" #variable
# yr = 2020 %>% as.character() #year
# # wd where processed rasters are stored
# wd = "scripts/refugia_defs/out/ROMS/vars_per_site_day_year_100m" 
# model = "gfdltv"

# Function line by line ---------------------------------------------------

stress1_fun <- function(weightings, window, warmweight, yr, var, wd, model) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  #NOTE BELOW: It's actually 100m 
  tempdata <- readRDS(paste0(wd, "/", model2, "_", yr, "_", var, "_daily_100m_masked.RDS"))
  site_vector <- as.character(unique(tempdata$site)) 
  
  if (sum(weightings/sum(weightings)) != 1) {
    stop("Weights do not = 1")
  } else { 
    wts <- weightings/sum(weightings)
    wtsp <- round(wts * 100, digits = 0) 
  }
  
  # pb <- progress_bar$new(
  #   format = "  Processing [:bar] :percent in :eta",
  #   total = length(site_vector),
  #   clear = FALSE,
  #   width = 60)
  
  stress_list <- as.list(rep(NA, length = length(site_vector)))
  names(stress_list) <- site_vector
  
  for (s in 1:length(site_vector)) { 
    #   pb$tick()
    d <- tempdata[tempdata$site == site_vector[s],] 
    expT <- data.frame(
      expectedT = rep(NA, length(d$date) - window),
      date = rep(NA, length(d$date) - window))
    #i = 1
    for (i in 1:(length(d$date) -window)) { #for each day i
      tsub <- d[i:(i + window-1),] 
      tsub$dayseq <- c(1:window) 
      tsub$wtsp <- wtsp
      texp <- tsub[rep(row.names(tsub), tsub$wtsp), 1:ncol(tsub) - 1]
      mod1 <- lm(data = texp, var ~ dayseq)
      expT$expectedT[i] <- predict(mod1, 
                                   list(dayseq = tsub$dayseq[window]))
      expT$date[i] <- as.character(tsub$date[window]) 
    } 
    
    expT$date <- as.Date(expT$date, format="%Y-%m-%d")
    d$date <- as.Date(d$date,format="%Y-%m-%d")
    d <- as.data.frame(d)
    d2 <- left_join(d, expT, by = "date")
    d2$Dstress <- d2$var - d2$expectedT
    stress <- d2
    stress$weightedDstress <- ifelse(stress$Dstress > 0, 
                                     stress$Dstress * warmweight, 
                                     stress$Dstress) 
    stress$weightedDstress[is.na(stress$weightedDstress)] <- 0
    stress$expectedT[is.na(stress$expectedT)] <- 0
    rm(i, tsub, texp, d2, d, mod1) 
    stress$Dstress[is.na(stress$Dstress)] <- 0
    stress$expectedT[is.na(stress$expectedT)] <- 0
    stress_list[[s]] <- stress
  } 
  
  tempdata_stress1 <- do.call("rbind",stress_list)
  tempdata_stress1$stress1_pos_vals <- abs(tempdata_stress1$Dstress)
  tempdata_stress1$stress1_pos_vals_weighted <- abs(tempdata_stress1$weightedDstress)
  rm(stress_list, wts, wtsp, s, stress, window)
  rownames(tempdata_stress1) <- NULL
  
  tempdata_stress1 <- tempdata_stress1 %>% 
    rename(expected_temp = expectedT,
           stress_delta_unwt = Dstress,
           stress_delta_wt = weightedDstress,
           stress_pos_wt = stress1_pos_vals_weighted,
           stress_pos_unwt = stress1_pos_vals)
  
  saveRDS(tempdata_stress1, paste0("out/def1/_1_stress_ts/", 
                                   model2, "/_", 
                                   yr, "_timeseries.RDS"))
  
  return(tempdata_stress1)
}


# Run function ------------------------------------------------------------

# This takes ages to run. Like a full day. Be warned. 

run_function <- function(yrs, modell) {
  for (t in yrs) {
    output_file <- paste0("out/def1/_1_stress_ts/", 
                          modell, "/_", t, "_timeseries.RDS")
    if (!file.exists(output_file)) {
      stress1_fun(weightings = c(0.1, 0.2, 0.4, 0.8), # weights for previous days
                  window = 4, # 4 day moving window
                  warmweight = 2, # weight warming X 2 (opposed to cooling)
                  var = "temp", 
                  yr = t, 
                  wd = "out/ROMS/vars_per_site_day_year_100m",
                  model = modell)
      print(paste0(modell, "_", t))
    } else {
      message(paste0("Warning: _", modell, "_", t, 
                     "_timeseries.RDS already exists. Skipping iteration"))
      next  }
  }
}

 run_function(yrs = c(1990:2100), modell = "ens")   
 pushoverr::pushover("done")

# run_function(yrs = c(1990:2100), modell = "gfdltv")   
# run_function(yrs = c(1990:2100), modell = "hadtv")   
# run_function(yrs = c(1990:2100), modell = "ipsltv")   

