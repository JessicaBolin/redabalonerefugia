# Delta rasters
# Red (-ve) = loss of refugia
# Blue (+ve) = gain of refugia
# White = no change
# Jessica Bolin
# May 2025

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")

# Function ----------------------------------------------------------------

# thresh = 50
# model = "ens"
# def = "def3"

deltarast <- function(thresh, model, def) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  hist <- rast(paste0(refugia_out_wd, "/", def, "/_5_persistence_rasts/",
                                  model2, "/_", thresh, "thresh_1990-2009.nc"))
  near <- rast(paste0(refugia_out_wd, "/", def, "/_5_persistence_rasts/",
                       model2, "/_", thresh, "thresh_2020-2049.nc"))
  long <- rast(paste0(refugia_out_wd, "/", def, "/_5_persistence_rasts/",
                      model2, "/_", thresh, "thresh_2070-2099.nc"))

  delta_near <- near-hist
  delta_far <- long-hist
  delta_mid <- long-near
  
  writeCDF(delta_near, 
           paste0(refugia_out_wd , "/", def, "/_7_delta_rasts/", model2, 
                  "/delta_rast_", thresh, "near_20202049-19902009.nc"),
           overwrite = T)
  writeCDF(delta_far, 
           paste0(refugia_out_wd , "/", def, "/_7_delta_rasts/", model2, 
                  "/delta_rast_", thresh, "far_20702099-19902009.nc"),
           overwrite = T)
  writeCDF(delta_mid, 
           paste0(refugia_out_wd , "/", def, "/_7_delta_rasts/", model2, 
                  "/delta_rast_", thresh, "mid_20702099-20202049.nc"),
           overwrite = T)
  
}

 