# Definition #2 
# We define the site-specific upper thermal limit (L_j) as one 
# standard deviation above the long-term mean of temperatures observed at site 

# Author: Jessica Bolin, adapted from Mikaela Provost
# Outputs: .rds for each year containing time series of stress for each day.
#         Stress is defined as 1 SD above yearly mean.
#         Located in out/def2/_1_stress_ts

# ETA: ~30 min 


# Dependencies ------------------------------------------------------------

library(tidyverse)
library(tictoc)
source("scripts/_helpers.R")

if (!dir.exists("out/def2/_1_stress_ts")) {
  dir.create("out/def2/_1_stress_ts")
  dir.create("out/def2/_1_stress_ts/ens")
  dir.create("out/def2/_1_stress_ts/gfdltv")
  dir.create("out/def2/_1_stress_ts/hadtv")
  dir.create("out/def2/_1_stress_ts/ipsltv")
}

if (!dir.exists("out/def2/_1_stress_ts_merged")) {
  dir.create("out/def2/_1_stress_ts_merged")
}

# Function ------------------------------------------------------------

 wd = "out/ROMS/vars_per_site_day_year_100m"
 yr = 2003
 var = "temp"
 model = "ens"

dhd_refugia <- function(wd, 
                        yr,
                        var,
                        model) {

  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }

tempdata <-  readRDS(paste0(wd, "/", model2, "_", yr, "_", var, "_daily_100m_masked.RDS"))
tempdata <- tempdata[tempdata$site %in% sites_100m,] #1571 sites (cells below 100m)
site_vector <- as.character(unique(tempdata$site)) 

if (var == "temp") {
  names(tempdata)[6] <- var
}

# Site-specific DHD threshold ---------------------------------------------

# 1 std dev + mean
site_thresholds <- data.frame(
  site = site_vector,
  threshold = rep(NA, length = length(site_vector)),
  site_mean = rep(NA, length = length(site_vector)),
  site_sd = rep(NA, length = length(site_vector)))

# Get the mean temperature experienced at the site for that year, the assoc.
# std dev., and the threshold for DHDs (i.e., site-specific upper thermal limit 
# which we define as mean + 1 SD as per Boch et al 2018. 

  site_thresholds <- tempdata %>%
    group_by(site) %>% 
    # fill in mean temp for the site (across the entire time period (i.e., year))
    summarise(site_mean = mean(temp), 
              site_sd = sd(temp),   # fill in standard deviation 
              # Threshold is one standard deviation above the average 
              # site-specific temp experienced at the site for that year 
              # (TIME CAN CHANGE)
              threshold = site_mean + site_sd) %>%  ###### THIS CAN CHANGE
    data.frame()
  
  tempdata_stress2 <- tempdata %>% 
    left_join(site_thresholds, by = "site")
  
# Get seasonal climatology for each site ----------------------------------

# use loess() and set span = 1.5 months
# span = fraction of time series that is 1.5 months
# span = 45 / number of days in time series (this can change)
  tempdata_stress3 <- tempdata_stress2 %>%
    mutate(climatology = numeric(length = nrow(.))) %>% 
    group_by(site) %>%
    mutate(index = row_number(),  # Create a sequence for each day
           climatology = predict(loess(temp ~ index, # temp ~ day of year
                                       data = cur_data(),  
                                       span = (45 / n())))) %>% # smoothing factor (ask MP why this...?)
    ungroup() %>%
    data.frame() %>% 
    dplyr::select(-index)  
  
# Calculate degrees above threshold ---------------------------------------

# c) climatology - threshold = temps above threshold (units: deg C) 
tempdata_stress4 <- tempdata_stress3 %>% 
  mutate(clim_minus_thres = climatology - threshold,
         stress_degC_above_threshold = ifelse(clim_minus_thres < 0, 0, 
                                              clim_minus_thres)) %>% 
  data.frame()
#above converts any negative temps (below threshold) to 0

saveRDS(tempdata_stress4, 
        paste0("out/def2/_1_stress_ts/", 
               model2, "/",
               "stresstimeseries_dhds_45dayclim_",
               yr, ".RDS"))

}


# Run function ------------------------------------------------------------


yrseq <- c(1990:2100)

for (i in 1:length(yrseq)) {
  dhd_refugia(wd = "out/ROMS/vars_per_site_day_year_100m",
                               yr = yrseq[i], var = "temp", model = "ens")
  print(paste0("model = ens", " year = ", yrseq[i]))
}

# 
# tic(); for (i in 1:length(yrseq)) {
#   dhd_refugia(wd = "out/ROMS/vars_per_site_day_year_100m",
#               yr = yrseq[i], var = "temp", model = "gfdltv")
#   print(paste0("model = gfdltv, year = ", yrseq[i]))
# }; toc() # 6 min for 2020-2100; 1.5 min for 1990-2019
# 
# for (i in 1:length(yrseq)) {
#   dhd_refugia(wd = "out/ROMS/vars_per_site_day_year_100m",
#               yr = yrseq[i], var = "temp", model = "hadtv")
#   print(paste0("model = hadtv, year = ", yrseq[i]))
# } 
# 
# tic(); for (i in 1:length(yrseq)) {
#   dhd_refugia(wd = "out/ROMS/vars_per_site_day_year_100m",
#               yr = yrseq[i], var = "temp", model = "ipsltv")
#   print(paste0("model = ipsltv, year = ", yrseq[i]))
# }; toc() # 6 min



