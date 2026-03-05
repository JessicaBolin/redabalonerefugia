source("scripts/_helpers.R")


area = "sonoma"

dothething_percdefs <- function(area) {
  
  df <- data.frame()
  emplist <- list()
  
  farcons <- rast(paste0("out/_ens/_3_delta_rasts/alldefs_", area, "_cons_far_20702099-19902019.nc"))
  nearcons <- rast(paste0("out/_ens/_3_delta_rasts/alldefs_", area, "_cons_near_20202049-19902019.nc"))
  farlib <- rast(paste0("out/_ens/_3_delta_rasts/alldefs_", area, "_lib_far_20702099-19902019.nc"))
  nearlib <-  rast(paste0("out/_ens/_3_delta_rasts/alldefs_", area, "_lib_near_20202049-19902019.nc"))
  
  if (area == "monterey") { 
    farcons_cr <- crop(farcons, ext(-122.1, -121.75, 36.23, 36.65))  
    nearcons_cr <- crop(nearcons, ext(-122.1, -121.75, 36.23, 36.65))  
    farlib_cr <- crop(farlib, ext(-122.1, -121.75, 36.23, 36.65))  
    nearlib_cr <- crop(nearlib, ext(-122.1, -121.75, 36.23, 36.65)) } 
  
  if (area == "sonoma") { 
    farcons_cr <- crop(farcons, so_ext)  
    nearcons_cr <- crop(nearcons, so_ext) 
    farlib_cr <- crop(farlib, so_ext)  
    nearlib_cr <- crop(nearlib, so_ext) } 
  
  if (area == "mendocino") { 
    farcons_cr <- crop(farcons, fb_ext)  
    nearcons_cr <- crop(nearcons, fb_ext) 
    farlib_cr <- crop(farlib, fb_ext)  
    nearlib_cr <- crop(nearlib, fb_ext) } 
  
  if (area == "channel_islands") { 
    farcons_cr <- crop(farcons, channel_islands)  
    nearcons_cr <- crop(nearcons, channel_islands) 
    farlib_cr <- crop(farlib, channel_islands)  
    nearlib_cr <- crop(nearlib, channel_islands) } 
  
  if (area == "gaviota") { 
    farcons_cr <- crop(farcons, ext(-120.5, -120, 34.35, 34.53))  
    nearcons_cr <- crop(nearcons, ext(-120.5, -120, 34.35, 34.53)) 
    farlib_cr <- crop(farlib, ext(-120.5, -120, 34.35, 34.53))  
    nearlib_cr <- crop(nearlib, ext(-120.5, -120, 34.35, 34.53)) } 
  

  # Calculate mean and sd of all grid cells in rasters
  farcons_cr_mean <- values(farcons_cr)[!is.nan(values(farcons_cr))] %>% mean
  farcons_cr_sd <- values(farcons_cr)[!is.nan(values(farcons_cr))] %>% sd
  nearcons_cr_mean <- values(nearcons_cr)[!is.nan(values(nearcons_cr))] %>% mean
  nearcons_cr_sd <- values(nearcons_cr)[!is.nan(values(nearcons_cr))] %>% sd
  farlib_cr_mean <- values(farlib_cr)[!is.nan(values(farlib_cr))] %>% mean
  farlib_cr_sd <- values(farlib_cr)[!is.nan(values(farlib_cr))] %>% sd
  nearlib_cr_mean <- values(nearlib_cr)[!is.nan(values(nearlib_cr))] %>% mean
  nearlib_cr_sd <- values(nearlib_cr)[!is.nan(values(nearlib_cr))] %>% sd
  
  # Add values to dataframe
  df[1, "area"] <- area
  df[1, "farcons_mean"] <- farcons_cr_mean
  df[1, "farcons_sd"] <- farcons_cr_sd
  df[1, "nearcons_mean"] <- nearcons_cr_mean
  df[1, "nearcons_sd"] <- nearcons_cr_sd
  df[1, "farlib_mean"] <- farlib_cr_mean
  df[1, "farlib_sd"] <- farlib_cr_sd
  df[1, "nearlib_mean"] <- nearlib_cr_mean
  df[1, "nearlib_sd"] <- nearlib_cr_sd

  
  return(df)
  
}

tmplist <- list()

for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) {  
    tmplist[[length(tmplist) + 1]] <- dothething_percdefs(area = i) 
    
  
}

tmplist
bigdf_percdef <- do.call("rbind", tmplist)
row.names(bigdf_percdef) <- NULL
bigdf_percdef


write.csv(bigdf_percdef, "out/sensitivity_analysis/_2_deltachange/delta_sensitivity_meansd_ensdefs.csv")

read.csv("out/sensitivity_analysis/_2_deltachange/delta_sensitivity_meansd_ensdefs.csv") 

