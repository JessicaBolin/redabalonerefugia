# 2. Calculate optimum temp /climatology for each site (Topt_sites)
# It’s the mean temperature at each site (across the entire time period). 
# SO I want a dataframe with the Topt value (climatology) at each site across 1990-2019 
# This is the average temperature that abalone experience historically

# Auhtor: Jessica Bolin
# April 2025; reran October 2025
# Part B - Calc Topt
# ETA: 30 min

#Parallel version! Fast

# Dependencies ------------------------------------------------------------

library(tidyverse)
library(parallel)

# Function ---------------------------------------------------------------

Topt_sites_run_parallel <- function(model, runrange) {
  
  if (model == "^zoom") {
    model2 <- "zoom"
  } else {
    model2 <- model
  }
  
  # Load temp data
  tempdata2 <- readRDS(paste0("out/def3/_0_calc_stress/climatology/climatologyprepdf_",
                              model2, "1990-2019.RDS"))
  
  # Unique site IDs
  site_vector <- as.character(unique(tempdata2$cellID))
  site_vector <- site_vector[runrange]
  
  # Function to calculate Topt for one site
  calc_site_mean <- function(site_id) {
    vals <- tempdata2[tempdata2$cellID == site_id, "val", drop = TRUE]
    mean_val <- mean(vals, na.rm = TRUE)
    return(data.frame(Site = site_id, Topt = mean_val))
  }
  
  # Run in parallel
  num_cores <- 16
  Topt_sites_list <- mclapply(site_vector, calc_site_mean, mc.cores = num_cores)
  
  # Combine results
  Topt_sites <- bind_rows(Topt_sites_list)
  
  # Save output
  saveRDS(Topt_sites, paste0("out/def3/_0_calc_stress/climatology/Topt_", model2,
                             "_", min(runrange), "-", max(runrange), ".RDS"))
}


# Run function ------------------------------------------------------------

#1571 is length of site_vector (i.e., number of sites/grid cells in state)
tic(); Topt_sites_run_parallel(model = "ens", runrange = 0:1571); toc() #9 min
Topt_sites_run_parallel(model = "gfdltv", runrange = 0:1571)
Topt_sites_run_parallel(model = "hadtv", runrange = 0:1571)
Topt_sites_run_parallel(model = "ipsltv", runrange = 0:1571)






