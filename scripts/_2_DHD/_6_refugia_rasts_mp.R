# REFUGIA MAPS - DEFINITION 2 updated with new thresholds

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")

# Calculate thresholds ----------------------------------------------------

# Calculate thresholds to use for refugia
# Note, below takes a while to read in
stress <- readRDS("out/def2/_1_stress_ts_merged/def2_timeseries_dhds_45dayclim_ens_allyrs.RDS")
# Doesn't make sense. Do it for each year. So refugia is relative to all Cali for that year. 

cumul_dhd <- stress %>%
  group_by(cellID, year) %>%
  summarise(dhd = sum(stress_degC_above_threshold)) %>% 
  data.frame

# Threshold informed by blob freq hist 

# Function ----------------------------------------------------------------

model = "ens"
area = "channel_islands"

state_rast <- function(model, area, thresh) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  
  # Read in stress raster
  r <- rast(paste0("out/def2/_2_stress_rasts/", model2, "_stress.nc")) 
  
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  
  if (area == "monterey" & thresh == "lib") {
    refugiathresh <- 3.1 
  } else if (area == "monterey" & thresh == "cons") {
    refugiathresh <- 3.1/2
  } else if (area == "sonoma" & thresh == "lib") {
    refugiathresh <- 5.044
  } else if (area == "sonoma" & thresh == "cons") {
    refugiathresh <- 5.044/2
  } else if (area == "mendocino" & thresh == "lib") {
    refugiathresh <- 5.044
  } else if (area == "mendocino" & thresh == "cons") {
    refugiathresh <- 5.044/2
  } else if (area == "channel_islands" & thresh == "lib") {
    refugiathresh <- 2.52
  } else if (area == "channel_islands" & thresh == "cons") {
    refugiathresh <- 2.52/2
  } else if (area == "gaviota" & thresh == "lib") {
    refugiathresh <- 5.68
  } else if (area == "gaviota" & thresh == "cons") {
    refugiathresh <- 5.68/2
  }
  
  # Matrix to define temporal threshold
  m <- c(0, refugiathresh/100, 0,  # numbers from 0-0.95 get 0 (no refugia)
         refugiathresh/100, 100000, 1)  #numbers from 0.95 to infinity get 1 (refugia)
  rclmat <- matrix(m, ncol = 3, byrow = T) #turn the above into matrix
  
  # Calculate binary refugia based on threshold
  refugiaR <- r <= refugiathresh # for each layer, is stress less than threshold
  refugiaRR <- refugiaR %>% raster::stack()
  refugiaRRR <- raster::calc(refugiaRR, 
                           fun = function(x) { ifelse(x, 1, 0) })
  # Turn into terra rast
  year_rast <- refugiaRRR %>% rast
  names(year_rast) <- names(stress_df)
  #plot(year_rast)
  
  # Save to output
  writeCDF(year_rast, 
           paste0("out/def2/_3_refugia_rasts_mp/", area, "_", 
                  thresh, "_", model2, "_allyrs.nc"),
           varname = "refugia", 
           unit = "0/1",
           split = T,
           overwrite = T)
  
}


# Run function ------------------------------------------------------------

tic(); for (k in c("ens", "gfdltv", "hadtv", "ipsltv")) { 
  for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) {
    state_rast(model = k, thresh = "lib", area = i)
    state_rast(model = k, thresh = "cons", area = i)
  } 
}; toc() #23 seconds



# Dummy check -------------------------------------------------------------

plot(rast("out/def2/_3_refugia_rasts_mp/channel_islands_lib_ens_allyrs.nc")[[6]],
     main = "PURPLE = ABALONE WILL DIE"); maps::map("state", add = T)
plot(rast("out/def2/_3_refugia_rasts_mp/channel_islands_cons_ens_allyrs.nc")[[6]],
     main = "PURPLE = ABALONE WILL DIE"); maps::map("state", add = T)
