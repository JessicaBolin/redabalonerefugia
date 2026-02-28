# Delta difference in persistence rasters
# Jessica Bolin
# May 2025
# ETA: Instant

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")

# Function ----------------------------------------------------------------

thresh = "lib"
model = "ens"
area = "monterey"

deltarast <- function(thresh, model, area) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  hist <- rast(paste0(refugia_out_wd, "/def2/_6_persistence_rasts_mp/",
                      model2, "/", area, "_", thresh, "_1990-2019.nc"))
  near <- rast(paste0(refugia_out_wd, "/def2/_6_persistence_rasts_mp/",
                      model2, "/", area,  "_", thresh, "_2020-2049.nc"))
  long <- rast(paste0(refugia_out_wd, "/def2/_6_persistence_rasts_mp/",
                      model2, "/", area, "_", thresh, "_2070-2099.nc"))
  
  delta_near <- near-hist
  delta_far <- long-hist
  delta_mid <- long-near
  
  writeCDF(delta_near, 
           paste0(refugia_out_wd , "/def2/_8_delta_rasts_mp/", model2, 
                  "/", area, "delta_rast_", thresh, "near_20202049-19902019.nc"),
           overwrite = T)
  writeCDF(delta_far, 
           paste0(refugia_out_wd , "/def2/_8_delta_rasts_mp/", model2, 
                  "/", area, "delta_rast_", thresh, "far_20702099-19902019.nc"),
           overwrite = T)
  writeCDF(delta_mid, 
           paste0(refugia_out_wd , "/def2/_8_delta_rasts_mp/", model2, 
                  "/", area, "delta_rast_", thresh, "mid_20702099-20202049.nc"),
           overwrite = T)
  
}


# Run function ------------------------------------------------------------

# Runs immediately 
for (k in c("ens")) {
  for (l in c("lib", "cons")) {
    for (j in c("sonoma", "mendocino", "monterey", "channel_islands", "gaviota")) {
      deltarast(thres = l, model = k, area = j) 
    }
  }
}


# Dirty viz ---------------------------------------------------------------

# Extract global min/max values and compute symmetric range
delta_near <- rast("out/def2/_8_delta_rasts_mp/ens/gaviotadelta_rast_libnear_20202049-19902019.nc")
vals <- c(global(delta_near, "min", na.rm = TRUE),
          global(delta_near, "max", na.rm = TRUE)) 
vals <- c(vals$min, vals$max)
max_abs <- max(abs(vals))  # symmetric around zero
cols <- colorRampPalette(c("red", "white", "blue"))(100)
plot(delta_near, col = cols, range = c(-max_abs, max_abs), 
     main = "Delta 2020–2049 vs 1990–2009")
# Red means = lost refugia 
# Blue means = gain refugia 

