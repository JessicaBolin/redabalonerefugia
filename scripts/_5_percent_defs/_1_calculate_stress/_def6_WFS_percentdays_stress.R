# Script explainer
# Percentage of days under 18˚C within each grid cell for each year in the 
# study period. WFS Definition: When abalone experience temperatures below 18˚C
# to coincide with the documented range of the pathogen

# Author: Jessica Bolin
# Created: Oct 2024, updated Jan 25, Apr 25
# Produces: Conglomerated .RDS file of the annual % of days each grid cell is 
# under 18˚C, for ALL projected years
# Output lives in: out/def6/_1_percent_days

#ETA 6 min

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
rr <- emptyrast_100 #%>% crop(., ext(-124.5, -116, 32, 38.91)) #crop to Pt Arena southwards
temp_path <- list.files(hist_roms_wd, full.names = T, pattern = "temp")

# Function ----------------------------------------------------------------

yr <- 1990:2100
i = 1
model = "ens"
temp_thresh = 18

percentdays <- function(yr, # Range of years to process
                        temp_thresh = 18, # Temp threshold
                        model) { 
  
  model2 <- model 
  listy <- list() #empty list
  
  for (i in 1:length(yr)) {
    
    temp <- temp_path[grep(yr[i], temp_path)]  #read in year of interest from ROMS
    temp <- temp[grep(model2, temp)] %>% readRDS()
    
    if ("var" %in% names(temp)) { #rename column if temp column is called var
      temp <- temp %>% dplyr::rename(., temp = var)
    }
    
    # Why am I doing this below?
    lats <- yFromCell(emptyrast_100, temp$cellID) # Isolate latitude of cell from cell ID
    temp$lat <- lats
    
    # Calculate % days based on definition 
    temp$refugia <- NA
    temp$refugia <- map_dbl(temp$temp, ~ ifelse(.x < temp_thresh, 1, 0))
    # iterates over the temp column, applies ifelse function to each row
    # ifelse, if the row temp is below 18, assign 1, otherwise, assign 0
    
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
                 "/def6/_1_percent_days/", model2, "_percent_days_under_", 
                 temp_thresh, "C_allyrs.RDS"))
}


# Run function ------------------------------------------------------------

tic(); percentdays(yr = 1990:2100, model = "ens"); toc() #1.6 min
percentdays(yr = 1990:2100, model = "gfdltv")
percentdays(yr = 1990:2100, model = "hadtv")
percentdays(yr = 1990:2100, model = "ipsltv")

# To reiteratiate: 
# refugiadays = number of days in year where temps are below 18˚C
# percent = percent of days in year where temps are below 18˚C
