# Create dataframes of number of refugia days per year based on definition

# Author: Jessica Bolin
# Created: April 2025
# This is for NorCal only, as NorCal spawning season is April to July.
# ETA: 5 min

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
rr <- emptyrast_100 
tempfiles = list.files(hist_roms_wd, full.names = T, pattern = "temp")
pHfiles = list.files(hist_roms_wd, full.names = T, pattern = "pH")

# NorCal ------------------------------------------------------------------

rrr <- crop(rr, c(-126, -117, 34.6, 45))
plot(rrr)
cellys <- cells(rrr)
extenty <- rrr %>% ext

# yr = 1990:2100
# tempthresh1 = 15.5
# tempthresh2 = 20.5
# phthresh = 7.5
# i = 67
# model = "ens"

percentdaysdf_norcal <- function(yr, # Range of years to process
                                tempthresh1 = 15.5, #min temp 1st part
                                tempthresh2 = 20.5, #max temp 1st part
                                phthresh = 7.5,
                                model) { 
  
model2 <- model 
  listy <- list() #empty list
  
  for (i in 1:length(yr)) {
    
    # Read in and preprocess daily temperature and pH data
    temp <- tempfiles[grep(yr[i], tempfiles)]  #read in year of interest
    temp <- temp[grep(model2, temp)] %>% readRDS()
    pH <- pHfiles[grep(yr[i], pHfiles)] 
    pH <- pH[grep(model2, pH)] %>% readRDS()
    if ("var" %in% names(temp)) { #rename column if temp column is called var
      temp <- temp %>% dplyr::rename(., temp = var)}
    if ("var" %in% names(pH)) { 
      pH <- pH %>% dplyr::rename(., pH = var)}
    if ("temp" %in% names(pH)) {
      pH <- pH %>% dplyr::rename(., pH = temp)}
    both <- suppressMessages(left_join(temp, pH, 
                                       by = c("cellID", "site", "date", "year", "model")))
    
    # Remove data that's outside spawning window
    both$month <- month(both$date)
    both <- both %>% 
      dplyr::filter(month %in% 4:7)
    
    # Remove eveyrhting above the socal extent thing (34.6)
    both$lats <- sub(".*_", "", both$site)
    #  sums %>% head
    both <- both %>% filter(lats >= extenty[3])
    # Define refugia - first part of definition
    both$refugia1 <- NA
    both$refugia1 <- ifelse(both$temp >= tempthresh1 & 
                              both$temp <= tempthresh2, 1, 0)
    # Second part - temps < 15.5 AND pH >7.5
    both$refugia2 <- NA
    both$refugia2 <- ifelse(both$temp < tempthresh1 & 
                              both$pH >= phthresh, 1, 0)
    # Create one column for total refugia 
    both$totalrefugia <- both$refugia1 + both$refugia2
    # If refugia = 2, force it to 1 
    for (j in 1:nrow(both)) {
      if (both$totalrefugia[j] == 2) {
        both$totalrefugia[j] <- 1
      }
    }
    
    yeary <- both$year %>% unique() 
    #dayinyear <- seas::year.length(yeary) #number of days in a year
    dayinseason <- 30 + 30 + 31 + 31 #number of days in a year

    # For the year of interest, create df of cell ID, number of refugia days 
    # according to def, and % refugia coverage for the year
    sums <- both %>% 
      group_by(cellID, site) %>% 
      summarise(refugiadays = sum(totalrefugia), .groups = "drop") %>% # Number of days
      mutate(percent = refugiadays/dayinseason*100, #As above, but % 
             year = yeary) %>% 
      data.frame 
    
    # sums %>% nrow; rrr %>% cells %>% length #should be the same - yes!
    
    listy[[i]] <- sums 
    print(yr[i])
  }
  
  # This is the big df for each grid cell, for each year, with % coverage
  biglist <- do.call(rbind, listy) 
  saveRDS(biglist, 
          paste0(refugia_out_wd, 
                 "/def5/_1_percent_days/norcal_socal/", model2, "_percent_days_allyrs_NorCal.RDS"))
}


# Run function ------------------------------------------------------------

tic(); for (j in c("ens", "gfdltv", "hadtv", "ipsltv")) {
  percentdaysdf_norcal(yr = 1990:2100, 
                      model = j)
  print(j)
}; toc() #5 minutes


# Test --------------------------------------------------------------------

rr <- readRDS("out/def5/_1_percent_days/norcal_socal/ens_percent_days_allyrs_NorCal.RDS")
rr$refugiadays %>% unique %>% tail %>% sum
rr$percent %>% unique %>% sum
tt <- readRDS("out/def5/_1_percent_days/norcal_socal/gfdltv_percent_days_allyrs_NorCal.RDS")
tt[4100:4110,]
tt$percent %>% unique %>% tail %>% sum
tt$refugiadays %>% unique %>% sum
tt <- readRDS("out/def5/_1_percent_days/norcal_socal/hadtv_percent_days_allyrs_NorCal.RDS")
tt[4100:4110,]
tt <- readRDS("out/def5/_1_percent_days/norcal_socal/ipsltv_percent_days_allyrs_NorCal.RDS")
tt[4100:4500,]

readRDS("out/def5/_1_percent_days/norcal_socal/ens_percent_days_allyrs_NorCal.RDS")$percent %>% unique %>% sum
readRDS("out/def5/_1_percent_days/norcal_socal/gfdltv_percent_days_allyrs_NorCal.RDS")$percent %>% unique %>% sum
readRDS("out/def5/_1_percent_days/hadtv_percent_days_allyrs_NorCal.RDS")$percent %>% unique %>% sum
readRDS("out/def5/_1_percent_days/ipsltv_percent_days_allyrs_NorCal.RDS")$percent %>% unique %>% sum
