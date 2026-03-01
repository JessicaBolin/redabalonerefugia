# % days when conditions are met: definition 3 (TPC)

# Author: Jessica Bolin
# Created: Apr 25; updated Oct 25
# Outputs: 
# .RDS/DF of % days in each grid cell for each year in "/def3/_1_percent_days/"

# #1. Percentage of days between refugia temp window within each grid cell for
# each year in the study period 
# TO reiterate = % days where refugia definition IS MET (i.e., % of refugia days)
# ETA ~5 min

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
emptyrast <- emptyrast_100
temp_path <- list.files(hist_roms_wd, full.names = T, pattern = "temp")

# Function ----------------------------------------------------------------

model = "ens"
yr = 1990:2100
i = 1

percentdays <- function(yr, model) { 
  
  model2 <- model 
  listy <- list() #empty list
  df <- readRDS(paste0("out/def3/_0_calc_stress/tpc_stress/", 
                       "stress_daily_ts_", model2, ".RDS"))
  refugiawindow <- df %>% group_by(cellID) %>% 
    dplyr::select(refugiamin = refugia_window_min, refugiamax = refugia_window_max) %>% 
    unique() %>% 
    data.frame()
  #refugiawindow %>% nrow #1571
  
  for (i in 1:length(yr)) {
    
    temp <- temp_path[grep(yr[i], temp_path)]  #read in year of interest from ROMS
    temp <- temp[grep(model2, temp)] %>% readRDS()
    
    if ("var" %in% names(temp)) { #rename column if temp column is called var
      temp <- temp %>% dplyr::rename(., temp = var)
    }
    
    lats <- yFromCell(emptyrast, temp$cellID) # Isolate latitude of cell from cell ID
    temp$lat <- lats
    
    # Get refugia temp window 
    temp3 <- left_join(temp, refugiawindow, by = "cellID")
    
    # Calculate % days based on definition 
    temp3$refugia <- NA
    head(temp3)
    temp2 <- temp3 %>%
      mutate(refugia = ifelse(temp >= refugiamin & temp <= refugiamax, 1, 0))
    
    yeary <- temp2$year %>% unique() #year
    dayinyear <- seas::year.length(yeary) #number of days in a year
    
    # df of cell ID, number of refugia days according to def, and % coverage
    sums <- temp2 %>% 
      group_by(cellID) %>% 
      summarise(refugiadays = sum(refugia)) %>%  #number of days below 18C
      mutate(percent = refugiadays/dayinyear*100, #As above, but % 
             year = yeary) %>% 
      data.frame 
    
    listy[[i]] <- sums 
    print(yr[i])
  }  
  
  # This is the big df for each grid cell, for each year, with % coverage
  biglist <- do.call(rbind, listy) 
  saveRDS(biglist, 
          paste0(refugia_out_wd, 
                 "/def3/_1_percent_days/", model2, "_percent_days_between_", 
                 "min", "_", "maxrefugia.RDS"))
}


# Run function ------------------------------------------------------------

tic(); percentdays(yr = 1990:2100, model = "ens"); toc() #117 seconds
percentdays(yr = 1990:2100, model = "gfdltv")
percentdays(yr = 1990:2100, model = "hadtv")
percentdays(yr = 1990:2100, model = "ipsltv")



# Test --------------------------------------------------------------------

rr <- readRDS("out/def3/_1_percent_days/ens_percent_days_between_min_maxrefugia.RDS")
head(rr); tail(rr); nrow(rr)
#rr <- readRDS("out/def3/_1_percent_days/gfdltv_percent_days_between_min_maxrefugia.RDS")
#head(rr); tail(rr); nrow(rr)
