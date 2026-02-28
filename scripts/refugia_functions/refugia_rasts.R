# Create rasts of refugia (0/1) using stress rasts
# Jessica Bolin
# May 2025
# Thresholds: 50% and 95% of the refugia conditions for the year/season must be met for refugia

source("scripts/_helpers.R")

generate_refugia_rasters <- function(models = c("ens", "gfdltv", "hadtv", "ipsltv"),
                                     thresholds = c(50, 95), #Percentage of year
                                     def, # Definition
                                     varname = "days",
                                     unit = "days") {
  
  refugia_rast <- function(model, persist_thresh) {
    
    model2 <- ifelse(model == "^zoom", "zoom", model)
    
    # Load raster data
    stress_df <- rast(paste0("out/", def, "/_2_percent_days_rasts/", 
                             model2, "_percentdays.nc")) 
    
    # Identify refugia: where stress exceeds threshold
    refugiaR <- stress_df >= persist_thresh
    refugiaRR <- raster::stack(refugiaR)
    refugiaRRR <- raster::calc(refugiaRR, fun = function(x) ifelse(x, 1, 0))
    
    year_rast <- rast(refugiaRRR)
    names(year_rast) <- names(stress_df)
    
    return(year_rast)
  }
  
  for (model in models) {
    for (thresh in thresholds) {
      cat("Processing:", def, " ", model, " threshold:", thresh, "\n")
      stress_rast <- refugia_rast(model, thresh)
      
      out_path <- paste0("out/", def, "/_3_refugia_rasts/", model, "_", 
                         thresh, "persistthresh_percentdays.nc")
      terra::writeCDF(stress_rast,
                      filename = out_path,
                      varname = varname,
                      unit = unit,
                      split = TRUE,
                      overwrite = TRUE)
    }
  }
}
