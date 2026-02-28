# Visualise time series of DHDs, not required, just interesting
# April 2025
# Jessica Bolin

library(tidyverse)

# Plot --------------------------------------------------------------------

# # Read in any model file
merged_data <- readRDS("out/def2/_1_stress_ts_merged/def2_timeseries_dhds_45dayclim_ens_allyrs.RDS")
dhd_df <- merged_data
site1 <- dhd_df %>%
  filter(site == site[500],
         year == 2060)
# Plot
#quartz()
par(mfrow=c(2,1))
plot(site1$date, site1$clim_minus_thres, type = "l",
     main = "Stress - climatology minus threshold (mean + 1 SD)",
     xlab = "Date", ylab = "Daily stress (˚C)")
abline(h=0, lty='dashed', col = "red")
plot(site1$date, site1$stress_degC_above_threshold, type = "l",
     main = "Stress - degrees above threshold (DHDs)",
     xlab = "Date", ylab = "Daily stress (˚C)")
site1$stress_degC_above_threshold %>% sum #This is DHDs (cumulative) for the year

merged_data %>% head
