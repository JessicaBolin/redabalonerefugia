# This calculates total stress for each grid cell and each site
# Code adapted from M. Provost
# Author: Jessica Bolin
# Created Sept 24, updated Oct 25

# Dependencies ------------------------------------------------------------

library(tidyverse)

# Calculate stress --------------------------------------------------------

#model = "ens"
#i = 1

stress_mod <- function(model) {
  
  ts_files <- list.files(paste0("out/def1/_1_stress_ts/", model), full.names = T)
  ts_stress_list <- list()
  ts_stress_vals_list <- list()
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  allfiles <- ts_files
  
  for (i in 1:length(allfiles)) {
    
    stress1 <- readRDS(allfiles[i])
    
    #### NOTE IF CHANGING TIME PERIOD, NEED TO INSERT CODE HERE
    # i.e., if want seasonal, monthly, fortnightly etc.
    # Subset to timeline of interest. For now, default to interannual variability
    # Add month and season variable
    stress1 <- stress1 %>% 
      mutate(month = month(date), 
             season = case_when(month %in% c('12', '1', '2') ~ 'winter', 
                                month %in% c('5', '4', '3') ~ 'spring',
                                month %in% c('6', '7', '8') ~ 'summer',
                                month %in% c('9', '10', '11') ~ 'fall'))
    
    ts_stress_vals_list[[i]] <- stress1
    
    # Take sum/integral (AUC) for total stress at site
    stress_df <- stress1 %>%
      group_by(site, year, cellID) %>%
      summarise(totalstress_weighted = sum(stress_pos_wt, na.rm = TRUE),
                totalstress_nonweighted = sum(stress_pos_unwt, na.rm = TRUE),
                .groups = 'drop') %>% 
      data.frame()
    
    ts_stress_list[[i]] <- stress_df
    #print(allfiles[i])
  }
  
  all_yrs_stress_vals <- do.call("rbind", ts_stress_vals_list)
  all_yrs_ts_stress <- do.call("rbind", ts_stress_list)
  
  # Take sum/integral (AUC) for total stress at site
  all_yrs_stress_vals <-  all_yrs_stress_vals %>%
    group_by(site, year, cellID) %>%
    mutate(totalstress_weighted = sum(stress_pos_wt, na.rm = TRUE),
           totalstress_nonweighted = sum(stress_pos_unwt, na.rm = TRUE)) %>%
    ungroup() %>% 
    data.frame()
  
  #all_yrs_stress_vals %>% tail(3) #this is stress (and total stress) for each day/site/year (i.e., 365 values)
  #all_yrs_ts_stress %>% tail(3) #this is total stress for each site and year (i.e. one value)
  
  # Save stress
  saveRDS(all_yrs_stress_vals, 
          paste0("out/def1/_2_total_stress/", model2,
                 "_stress_metrics_daily_persiteyear.RDS"))
  
  saveRDS(all_yrs_ts_stress, 
          paste0("out/def1/_2_total_stress/", model2, 
                 "_stress_metrics_cumulative_persiteyear.RDS"))
  
}


# Run function ------------------------------------------------------------

tic(); stress_mod("ens"); toc() #8 min
stress_mod("gfdltv")
stress_mod("ipsltv")
stress_mod("hadtv")


