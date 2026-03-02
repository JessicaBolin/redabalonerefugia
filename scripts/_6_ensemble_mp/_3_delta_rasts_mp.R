# Delta rasts
# Jessica Bolin
# May 2025; updated October 25
# ENSEMBLED; ETA 4 seconds!

# -ve = loss of refugia
# +ve = gain of refugia
# 0 = no change

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")

# Function ----------------------------------------------------------------

# area = "gaviota"
# what = "optperf"
# persist_thresh = "lib"

deltarast <- function(persist_thresh, 
                      what,
                      area) {
  
  hist <- rast(paste0(refugia_out_wd, "/_ens/_2_persistence_rasts/",
                      what, "_", area, "_", persist_thresh, "_1990-2019.nc"))
  near <- rast(paste0(refugia_out_wd, "/_ens/_2_persistence_rasts/",
                      what, "_", area, "_", persist_thresh, "_2020-2049.nc"))
  long <- rast(paste0(refugia_out_wd, "/_ens/_2_persistence_rasts/",
                      what, "_", area, "_", persist_thresh, "_2070-2099.nc"))
  
  delta_near <- near-hist
  delta_far <- long-hist
  
  
  #values(delta_far)  %>% mean(na.rm=T) #-17.80556
  
   # plot(delta_near, range = c(-30, 30))
   # plot(delta_far, range = c(-30, 30))

  writeCDF(delta_near, 
           paste0(refugia_out_wd, "/_ens/_3_delta_rasts/", what, "_",
                  area, "_", persist_thresh, "_near_20202049-19902019.nc"),
           overwrite = T)
  writeCDF(delta_far, 
           paste0(refugia_out_wd, "/_ens/_3_delta_rasts/", what, "_",
                  area, "_", persist_thresh, "_far_20702099-19902019.nc"),
           overwrite = T)
  
}


# Function ----------------------------------------------------------------

for (i in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (j in c("lib", "cons")) {
    for (h in c("alldefs", "thermal", "optperf")) {
      deltarast(area = i, persist_thresh = j, what = h)
      deltarast(area = i, persist_thresh = j, what = h)
      deltarast(area = i, persist_thresh = j, what = h)
    }
  }
}

