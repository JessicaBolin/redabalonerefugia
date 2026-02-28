# Jessica Bolin
# April 2025
# This takes the individual yearly .RDS files created in the previous script
# and merges them. 
# Outputs four .RDS files (1.49 GB each) in scripts/refugia_defs/out/def2/_1_stress_ts_merged

# ETA: 25-30 min 

# Read in DHD stress data and merge ---------------------------------------

#model = "ens"

merge_mod <- function(model) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  allfiles <- list.files(paste0("out/def2/_1_stress_ts/", 
                                model2), full.names = T)
  allfiles2 <- allfiles
  data_list <- list()
  
  for (file in allfiles2) {
    data <- readRDS(file)
    data_list[[file]] <- data  
  }
  
  merged_data <- do.call(rbind, data_list)
  rownames(merged_data) <- NULL
  saveRDS(merged_data, 
          paste0("out/def2/_1_stress_ts_merged/", 
                 "def2_timeseries_dhds_45dayclim_", 
                 model2, "_allyrs.RDS"))
}


# Run function ------------------------------------------------------------

merge_mod("ens") 
#tic(); merge_mod("gfdltv"); toc()  # 6 minutes
#merge_mod("ipsltv")
#merge_mod("hadtv")

