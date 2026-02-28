# Initial data viz (time series) of stress metrics
# NOT MAPS, just time series
# Not needed for projections, just interesting to visualise
# Jessica Bolin
# Sep 2024, updated Jan 25, April 25

# Dependencies ------------------------------------------------------------

library(tidyverse)

# Takes a while to read in 
ensvals <- readRDS("out/def1/_2_total_stress/ens_stress_metrics_daily_persiteyear.RDS")
gfdlvals <- readRDS("out/def1/_2_total_stress/gfdltv_stress_metrics_daily_persiteyear.RDS")
ipslvals <- readRDS("out/def1/_2_total_stress/ipsltv_stress_metrics_daily_persiteyear.RDS")
hadvals <- readRDS("out/def1/_2_total_stress/hadtv_stress_metrics_daily_persiteyear.RDS")

all_yrs_stress_vals <- rbind(ensvals)#, gfdlvals, ipslvals, hadvals)
rm(ensvals) #, gfdlvals, ipslvals, hadvals)

# Visualise ---------------------------------------------------------------

stressdf <- subset(all_yrs_stress_vals, year == "2020") # Subset for a time period
stressdf <- subset(stressdf, model == "ens") # Choose a model 

# Choose a site/cell 
site1 <- subset(stressdf, site == "-117.181_32.648")
#quartz()
par(mfrow=c(2,2))
plot(site1$date, site1$stress_pos_wt, type = "l", 
     main = "Weighted daily stress (absolute vals)",
     xlab = "Date", ylab = "Daily stress (˚C)")
plot(site1$date, site1$stress_pos_unwt, type = "l", 
     main = "Unweighted daily stress (absolute vals)",
     xlab = "Date", ylab = "Daily stress (˚C)")
plot(site1$date, site1$stress_delta_wt, type = "l", 
     main = "Weighted Daily Stress (warm + cool)",
     xlab = "Date", ylab = "Daily stress (˚C)")
abline(h=0, lty='dashed', col = "red")
plot(site1$date, site1$stress_delta_unwt, type = "l", 
     main = "Unweighted Daily Stress (warm + cool)",
     xlab = "Date", ylab = "Daily stress (˚C)")
abline(h=0, lty='dashed', col = "red")


