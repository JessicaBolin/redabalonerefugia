# 2. Calculate optimum temp /climatology for each site (Topt_sites)
# It’s the mean temperature at each site (across the entire time period). 
# SO I want a dataframe with the Topt value (climatology) at each site across 1990-2019. 
# This is the average temperature that abalone experience historically

# Auhtor: Jessica Bolin
# April 2025; checked October 2025 (100m coastal cells)
# Part A - prepare climatology
# ETA 2 min

# Dependencies ------------------------------------------------------------

library(tidyverse)
#model = "hadtv"

# Function to calc climatology --------------------------------------------

Topt_sites_prep <- function(model) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  # Reads in temperature for each cell for each day in the climatology period
  emplist <- list()
  for (i in 1990:2010) {
    emplist[[i-1989]] <- readRDS(paste0(
      "out/def3/_0_calc_stress/time_series_extract/temp_", i, "_zoom.RDS"))
  }
  for (i in 2011:2019) {
    emplist[[i-1989]] <- readRDS(paste0(
      "out/def3/_0_calc_stress/time_series_extract/temp_", i, "_", 
      model2, ".RDS"))
  }
  
  #Now, bind all elements of tempdata into one dataframe
  tempdata <- list()
  for (i in 1:length(emplist)) { # 12 seconds
    tempdata[[i]] <- do.call("rbind", emplist[[i]])
  }
  tmp <- do.call("rbind", tempdata)
 # tmp %>% head; tmp %>% tail
  saveRDS(tmp,    # Takes ~10 seconds to save
          paste0("out/def3/_0_calc_stress/climatology/climatologyprepdf_",
                 model2, "1990-2019.RDS"))
  rm(emplist, tempdata, tmp)
}


# Function ----------------------------------------------------------------

tic(); for (m in c("hadtv", "gfdltv", "ipsltv", "ens")) {
  Topt_sites_prep(model = m)
  print(m)
  }; toc()


# Test --------------------------------------------------------------------

#rr <- readRDS("out/def3/_0_calc_stress/climatology/climatologyprepdf_hadtv1990-2019.RDS")
#head(rr)
# cellID     lat       lon       date       val model
# 1     49 41.9864 -124.3890 1990-01-01  9.637289  zoom
# 2     50 41.9864 -124.3558 1990-01-01  9.807025  zoom
# 3     51 41.9864 -124.3226 1990-01-01  9.893590  zoom
# 4     52 41.9864 -124.2893 1990-01-01  9.951808  zoom
# 5     53 41.9864 -124.2561 1990-01-01 10.094742  zoom
# 6     54 41.9864 -124.2229 1990-01-01 10.292480  zoom
nrow(rr) #17213447

