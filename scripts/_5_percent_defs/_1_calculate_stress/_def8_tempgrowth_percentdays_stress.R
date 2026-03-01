# % days when conditions are met
# Def 8 - when temps are between 16-19˚C  = refugia. # Maximises growth rate 

# Author: Jessica Bolin
# Created: Nov 24, updated Jan 25, Apr 25
# Outputs: 
# .RDS/DF of % days in each grid cell for each year in "/def6/_1_percent_days/"

# #1. Percentage of days under between 16-19˚C within each grid cell for each year in the 
# study period


# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
emptyrast <- emptyrast_100
temp_path <- list.files(hist_roms_wd, full.names = T, pattern = "temp")

# Function ----------------------------------------------------------------

# model = "ens"
# yr = 2020:2100
# i = 69
# temp_thresh_max = 19
# temp_thresh_min = 16

percentdays <- function(yr, # Range of years to process
                        temp_thresh_max = 19, # Temp threshold
                        temp_thresh_min = 16,
                        model # ESM 
) { 
  
   model2 <- model 
  listy <- list() #empty list
  
  for (i in 1:length(yr)) {
    
    temp <- temp_path[grep(yr[i], temp_path)]  #read in year of interest from ROMS
    temp <- temp[grep(model2, temp)] %>% readRDS()
    
    if ("var" %in% names(temp)) { #rename column if temp column is called var
      temp <- temp %>% dplyr::rename(., temp = var)
    }
    
    lats <- yFromCell(emptyrast, temp$cellID) # Isolate latitude of cell from cell ID
    temp$lat <- lats

    # Calculate % days based on definition 
    temp$refugia <- NA
    temp$refugia <- map_dbl(temp$temp, ~ ifelse(.x < temp_thresh_max & 
                                                  .x > temp_thresh_min, 1, 0))    
    yeary <- temp$year %>% unique() #year
    dayinyear <- seas::year.length(yeary) #number of days in a year
    
    # df of cell ID, number of refugia days according to def, and % coverage
    sums <- temp %>% 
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
                 "/def8/_1_percent_days/", model2, "_percent_days_between_", 
                 temp_thresh_min, "-", temp_thresh_max, "C_", ".RDS"))
}


# Run function ------------------------------------------------------------

tic(); percentdays(yr = 1990:2100, model = "ens"); toc() #117 seconds
percentdays(yr = 1990:2100, model = "gfdltv")
percentdays(yr = 1990:2100, model = "hadtv")
percentdays(yr = 1990:2100, model = "ipsltv")


