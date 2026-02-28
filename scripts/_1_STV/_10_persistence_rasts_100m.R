# Persistence of refugia for Def #1
# Jessica Bolin
# Persistence of refugia on multiple timescales

# Outputs: NetCDFs for each threshhold, model and persistence time period combo in 
#"out/def1/_7_persistence_rasts"


# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
rr <- emptyrast_100

# Function ----------------------------------------------------------------

# model = "ens"
# yr_range <- 2020:2049
# i = 1
# stressthresh = "lib"
# area = "channel_islands"

persist <- function(model, 
                    yr_range, 
                    stressthresh, 
                    area) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  # Percent of time in the time period where refugia conditions are met
  listy <- list.files("out/def1/_4_refugia_rasts_mp/", full.names = T)
  listy <- listy[grep(stressthresh, listy)]
  listy <- listy[grep(model2, listy)]
  listy <- listy[grep(area, listy)]
  
  biglist <- rast(listy)
  
  sb_biglist <- biglist[[names(biglist) %in% yr_range]]
  #sb_biglist %>% plot
 
 # I want % persistence of refugia over this time period for each cell
 # So for each cell, I want to calculate the % of time there is a 1 across the 10 year time period
 # Convert the raster values to 1s and 0s: 1 if the value is 1, else 0
 sum_raster <- sum(sb_biglist)   # Sum the 1's across all layers for each cell
 #plot(sum_raster)
 # Calculate the percentage persistence for each cell
 persistence_raster <- sum_raster / nlyr(sb_biglist) * 100
 names(persistence_raster) <- paste0(min(yr_range), "-", max(yr_range))
 #plot(persistence_raster, main = "% Persistence of Refugia Over Time")
  
  terra::writeCDF(persistence_raster, 
                  paste0("out/def1/_7_persistence_rasts_mp/",
                         model2, "/", area, "_", stressthresh, "thresh", "_",
                         min(yr_range), "-", max(yr_range), ".nc"), 
                  overwrite = T,
                  split = T)
  
}


# Run function ------------------------------------------------------------


tic(); for (k in c("ens")) {
  for (i in c("lib", "cons")) {
    for (j in c("sonoma", "mendocino", "monterey", "channel_islands", "gaviota")) {
    persist(model = k, yr_range = 1990:2019, stressthresh = i, area = j) 
    persist(model = k, yr_range = 2020:2049, stressthresh = i, area = j) 
    persist(model = k, yr_range = 2070:2099, stressthresh = i,  area = j) 
    } 
  }
}; toc() # 25 sec 



# Plot/dummy check ------------------------------------------------------------

test <- rast("out/def1/_7_persistence_rasts_mp/ens/channel_islands_libthresh_1990-2019.nc")
plot(test); values(test) %>% unique %>% sum(na.rm=T)
test <- rast("out/def1/_7_persistence_rasts_mp/ens/channel_islands_libthresh_2020-2049.nc")
plot(test); values(test) %>% unique %>% sum(na.rm=T)
test <- rast("out/def1/_7_persistence_rasts_mp/ens/channel_islands_libthresh_2070-2099.nc")
plot(test); values(test) %>% unique %>% sum(na.rm=T)


