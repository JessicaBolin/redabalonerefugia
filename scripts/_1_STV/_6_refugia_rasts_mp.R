# Raster of refugia for STV Def #1
# Jessica Bolin
# Refugia definition threshold: When temps are below the threshold of accumulated stress

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")


# Statemap Function ----------------------------------------------------------------

model = "ens"
area = "channel_islands"
thresh = "cons"

rast_refugia <- function(model,
                         area, thresh = c("lib", "cons")) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  

  # Read in stress raster
  r <- rast(paste0("out/def1/_3_stress_rasts/", model2, "_stress.nc"))
  
  if (area == "monterey") { r <- r %>% crop(ext(-122.1, -121.75, 36.23, 36.65)) } 
  if (area == "sonoma") { r <- r %>% crop(so_ext) } 
  if (area == "mendocino") { r <- r %>% crop(fb_ext) } 
  if (area == "channel_islands") { r <- r %>% crop(channel_islands) } 
  if (area == "gaviota") { r <- r %>% crop(ext(-120.5, -120, 34.35, 34.53)) } 
  
  if (area == "monterey" & thresh == "lib") {
    refugiathresh <- 13.93033 
  } else if (area == "monterey" & thresh == "cons") {
    refugiathresh <- 13.93033/2
  } else if (area == "sonoma" & thresh == "lib") {
    refugiathresh <- 11.97687
  } else if (area == "sonoma" & thresh == "cons") {
    refugiathresh <- 11.97687/2
  } else if (area == "mendocino" & thresh == "lib") {
    refugiathresh <- 15.96025
  } else if (area == "mendocino" & thresh == "cons") {
    refugiathresh <- 15.96025/2
  } else if (area == "channel_islands" & thresh == "lib") {
    refugiathresh <- 13.23757
  } else if (area == "channel_islands" & thresh == "cons") {
    refugiathresh <- 13.23757/2
  } else if (area == "gaviota" & thresh == "lib") {
    refugiathresh <- 15.05632
  } else if (area == "gaviota" & thresh == "cons") {
    refugiathresh <- 15.05632/2
  }f
  
  # Matrix to define temporal threshold
  m <- c(0, refugiathresh/100, 0,  # numbers from 0-0.95 get 0 (no refugia)
         refugiathresh/100, 100000, 1)  #numbers from 0.95 to infinity get 1 (refugia)
  rclmat <- matrix(m, ncol = 3, byrow = T) #turn the above into matrix
  
  
  # Calculate binary refugia based on threshold
 # plot(r[[1]])
  refugiaR <- r <= refugiathresh 
  refugiaRR <- refugiaR %>% raster::stack()
  refugiaRRR <- raster::calc(refugiaRR, 
                             fun = function(x) { ifelse(x, 1, 0) })
  # Turn into terra rast
  year_rast <- refugiaRRR %>% rast
  names(year_rast) <- names(r)
 # plot(year_rast[[1]])
  # Save to output
  writeCDF(year_rast, 
           paste0("out/def1/_4_refugia_rasts_mp/", area, "_",
                  thresh, "_", model2, "_allyrs.nc"),
           varname = "refugia", 
           unit = "0/1",
           split = T,
           overwrite = T)
  
}


# Run function ------------------------------------------------------------

tic(); for (k in c("ens",
  "gfdltv", "hadtv", "ipsltv")) { 
  for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) {
  rast_refugia(model = k, area = i, thresh = "lib")
  rast_refugia(model = k, area = i, thresh = "cons")
  }
}; toc() #20 seconds



# Test -------------------------------------------------------------------

rr <- rast("out/def1/_4_refugia_rasts_mp/channel_islands_cons_ens_allyrs.nc")
rr[[27]] %>% plot 
rr <- rast("out/def1/_4_refugia_rasts_mp/channel_islands_lib_ens_allyrs.nc")
rr[[27]] %>% plot 

