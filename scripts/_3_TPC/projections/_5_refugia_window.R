# Jessica Bolin
# April 2025
# Anything above the 80th percentile = refugia
# So this finds the temperature range for the 'refugia window' based on the TPC
# Outputs .RDS in out/def3/_0_calc_stress/tpc_stress/stress_daily_ts_gfdltv.RDS
# ETA 3 min

# Dependenices ------------------------------------------------------------

library(tidyverse)
library(tictoc)

# Function ----------------------------------------------------------------

#model = "gfdltv"

refugia_TPC <- function(model) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  df <- readRDS(paste0(
    "out/def3/_0_calc_stress/refugia/stress_refugia_ts_", model2, ".RDS"))
  
  # for each cellID, calculate the refugia temp window
  # So using the absolute values of stress, calc
  #This creates the refugia "temperature window" for each site based on low stress
  # values (specifically, the lowest 50% of stress4_abs values):
  refwin <- df %>% group_by(cellID) %>% 
    summarise(refugia_window_min = min(val[stress4_abs <= quantile(stress4_abs, 0.8)], 
                                       na.rm = TRUE),
              refugia_window_max = max(val[stress4_abs <= quantile(stress4_abs, 0.8)], 
                                       na.rm = TRUE))
  dff <- left_join(df, refwin, by = "cellID")
  # SO. Each site within the climatology (30 years) has its own refugia window.
  # So for site 1, it has one value for min and max refugia window within the entire 30 years
  # Assumes site-specific thermal tolerances
  #dff$date %>% range
  #tail(dff); head(dff)
  dff$refugia_window_max %>% unique %>% quantile()
  saveRDS(dff, 
          paste0("out/def3/_0_calc_stress/tpc_stress/stress_daily_ts_", model2, ".RDS"))
  
}


# Run function ------------------------------------------------------------
 
tic(); refugia_TPC("gfdltv"); toc() #35 seconds - DONE
refugia_TPC("ipsltv")
refugia_TPC("hadtv")
refugia_TPC("ens")


# Test --------------------------------------------------------------------

rr <- readRDS("out/def3/_0_calc_stress/tpc_stress/stress_daily_ts_ens.RDS")
head(rr) #This is full df of temp for each site, absolute stress, and refugia temp window
range(rr$date) #"1990-01-01" "2019-12-31"
rr %>% group_by(cellID) %>% summarise(min = refugia_window_min %>% unique,
                                      max = refugia_window_max %>% unique)
#There is ONE refugia min and max value per site, across the climatology
