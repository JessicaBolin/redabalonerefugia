# Def 6 - when oxygen is below 2mg/L
# Percent days in a year when conditions is met

# Author: Jessica Bolin
# Created: Nov 24, Apr 25
# Outputs .RDS/dataframes in out/def7/_1_percent_days

# #1. Percentage of days under between 16-19˚C within each grid cell for each year in the 
# study period

# ETA 6 min

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
rr <- emptyrast_100 
o2_path <- list.files(hist_roms_wd, full.names = T, pattern = "oxygen")

# Function ----------------------------------------------------------------

# model = "ens"
# yr = 2020:2100
# i = 77
# o2_thresh = 2

percentdays <- function(yr, # Range of years to process
                        o2_thresh = 2,
                        model) { 
  
  model2 <- model 
  listy <- list() #empty list
  
  for (i in 1:length(yr)) {
    
    o2 <- o2_path[grep(yr[i], o2_path)] 
    o2 <- o2[grep(model2, o2)] %>% readRDS() #read in year of interest
    if ("var" %in% names(o2)) { #rename column if o2 column is called var
      o2 <- o2 %>% dplyr::rename(., o2 = var)
    }
    
    # Convert units into mg/L
    # ROMS units are in millimole_oxygen meter-3
    o2$o2_mgL <- conv_O2_mg_per_L(o2$o2)
    # Calculate refugia based on definition 
    o2$refugia <- NA
    o2$refugia <- map_dbl(o2$o2_mgL, ~ ifelse(.x > o2_thresh, 1, 0))
    yeary <- o2$year %>% unique() #year
    dayinyear <- seas::year.length(yeary) #number of days in a year
    
    lats <- yFromCell(rr, o2$cellID) # Isolate latitude of cell from cell ID
    o2$lat <- lats
    
    # df of cell ID, number of refugia days according to def, and % coverage
    sums <- o2 %>% 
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
                 "/def7/_1_percent_days/", model2, "_percent_days_under_", 
                 o2_thresh, "mgL_allyrs.RDS"))
}


# Run function ------------------------------------------------------------

tic(); percentdays(yr = 1990:2100, model = "ens"); toc() #1.6 min
percentdays(yr = 1990:2100, model = "gfdltv")
percentdays(yr = 1990:2100, model = "hadtv")
percentdays(yr = 1990:2100, model = "ipsltv")


