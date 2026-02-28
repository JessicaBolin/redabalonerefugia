# Generic function for calculating percent days rasts
# Jessica Bolin 
# May 2025

source("scripts/_helpers.R")
rr <- emptyrast_100 

  model = "ens"
  yr = 2050
 def = "def3"
# k = "ens"

percentdays_rasts <- function(model, yr, def) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  filey <- list.files(paste0("out/", def, "/_1_percent_days"), full.names = T)
 # filey <- filey[grep("80AMI", filey)]
  
  rr <- readRDS(filey[grep(model2, filey)]) %>% filter(year == yr)
  rrr <- emptyrast_100
  rrr[cells(rrr)] <- rr$percent   # Force % into empty raster
  values(rrr) <- replace_nan_with_na(values(rrr)) # Replace NaN values with NA
  time(rrr) <- rr$year %>% unique
  names(rrr) <- paste0("%days refugia met")
  #plot(rrr)
  return(rrr)
} 

perc_rasts <- function(modells = c("ens", "gfdltv", "hadtv", "ipsltv"),
                       yrst = 1990,
                       yrend = 2100,
                       def) {
  
  for (k in modells) {
    
    # Create empty raster with 80 years
    combined_raster <- rast(ncol = ncol(emptyrast_100), nrow = nrow(emptyrast_100), 
                            nlyr = length(yrst:yrend), 
                            extent = ext(emptyrast_100), 
                            crs = crs(emptyrast_100))
    
    
    for (i in c(yrst:yrend)) { # Get stress for each year, add to combined_raster
      stress_rast <- percentdays_rasts(yr = i, model = k, def = def) 
      layer_num <- i - yrst + 1  #rasterlayer number corresponds to year
      combined_raster[[layer_num]] <- stress_rast 
      names(combined_raster[[layer_num]]) <- as.character(i)
      
    }
    
    # save the raster of % days
    terra::writeCDF(combined_raster, 
                    paste0(refugia_out_wd, "/", def, "/_2_percent_days_rasts/", 
                           k, "_percentdays.nc"), 
                    varname = "days", 
                    unit = "days",
                    split = T,
                    overwrite = T)
    print(paste0(def, " | model = ", k))
    
  }
}


