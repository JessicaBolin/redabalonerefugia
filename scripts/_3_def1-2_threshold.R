# Get site-specific thresholds that are biologically meanginful to inform
# temporal thresholds for Defs 1 and 2, informed from stress experienced
# during The Blob (2014-2016)

# Author: Jessica Bolin
# Created August 2025, Checked October 2025

# Mikaela mtg Aug '25
# Problem: need to justify the thermal threshold I'm using for cumulative
# Stress is actually a realistic number. Currently we're using 10 and 30˚C 
# for liberal and conservative respectively. 

# Suggestion: 
# - Get time series of daily temperature during Blob years (2015 - 2016) for each site
# - Then run STV function and get time series of daily stress for same period (for each site)
# - Take the cumulative stress of this over the 2 years. So each site will have 
#   ONE cumulative stress value for the two years. This represents a stress 
#   value for an actual stressful period in time for abalone. 
#- Look at the distribution of cumulative temperatures per site. Frequency on 
#   y axis, cumulative value on x axis. This will plot a line distribution. 
#   Top number at the top of the curve is the mean/50%, which I can choose as 
#   the threshold (or use as guidance for the threshold). 


# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
library(tidyverse)
rr <- emptyrast_100


# STV definition ----------------------------------------------------------

# Step 1. Time series of daily temp during Blob years ---------------------

# Blob years = 2014-2015-2016

# These already exist at savingabalone/out/def1/_1_stress_ts/ens
rr2 <- list.files("out/def1/_1_stress_ts/ens", pattern = "2014", full.names = T)
rr <- list.files("out/def1/_1_stress_ts/ens", pattern = "2015", full.names = T)
rr1 <- list.files("out/def1/_1_stress_ts/ens", pattern = "2016", full.names = T)
all <- readRDS(rr)
all1 <- readRDS(rr1)
all2 <- readRDS(rr2)
all <- rbind(all, all1, all2)


# 3. Calcuylate stress (each year) ----------------------------------------

# OK so I want to do this for each location

tmp <- readRDS("out/def1/_2_total_stress/ens_stress_metrics_cumulative_persiteyear.RDS")
head(tmp)
tmpp <- tmp %>% filter(year == c(2014, 2015, 2016))

hist(subset(tmpp, year == 2014)$totalstress_weighted)
mean(subset(tmpp, year == 2014)$totalstress_weighted)
quantile(subset(tmpp, year == 2014)$totalstress_weighted)

hist(subset(tmpp, year == 2015)$totalstress_weighted)
mean(subset(tmpp, year == 2015)$totalstress_weighted)
quantile(subset(tmpp, year == 2015)$totalstress_weighted)

hist(subset(tmpp, year == 2016)$totalstress_weighted)
mean(subset(tmpp, year == 2016)$totalstress_weighted)
quantile(subset(tmpp, year == 2016)$totalstress_weighted)

(median(subset(tmpp, year == 2014)$totalstress_weighted) + 
    median(subset(tmpp, year == 2015)$totalstress_weighted) +
    median(subset(tmpp, year == 2016)$totalstress_weighted)) / 3
# 12.02166 is the mean cumulative stress per year experienced during a known stressul event (BLOB)
# THIS IS ABOVE FOR THE ENTIRE STATE!

# Narrow down to each case study location

head(tmpp) #need to find cellIDs corresponding to each case study region


# CANNEL ISLANDS
chan_cells <- cells(rr, channel_islands)
tmpp_chan <- tmpp %>% filter(cellID %in% chan_cells)
tmpp_chan
(median(subset(tmpp_chan, year == 2014)$totalstress_weighted) + 
    median(subset(tmpp_chan, year == 2015)$totalstress_weighted) +
    median(subset(tmpp_chan, year == 2016)$totalstress_weighted)) / 3
#13.23757 for channel islands

# GAVIOTA
chan_cells <- cells(rr, gaviota)
tmpp_chan <- tmpp %>% filter(cellID %in% chan_cells)
(median(subset(tmpp_chan, year == 2014)$totalstress_weighted) + 
    median(subset(tmpp_chan, year == 2015)$totalstress_weighted) +
    median(subset(tmpp_chan, year == 2016)$totalstress_weighted)) / 3
#[1] 15.05632 for gaviota

# MONTERYE
chan_cells <- cells(rr, mb_ext)
tmpp_chan <- tmpp %>% filter(cellID %in% chan_cells)
(median(subset(tmpp_chan, year == 2014)$totalstress_weighted) + 
    median(subset(tmpp_chan, year == 2015)$totalstress_weighted) +
    median(subset(tmpp_chan, year == 2016)$totalstress_weighted)) / 3
#[1] 13.93033 # for monterey

# SONOMA
chan_cells <- cells(rr, so_ext)
tmpp_chan <- tmpp %>% filter(cellID %in% chan_cells)
(median(subset(tmpp_chan, year == 2014)$totalstress_weighted) + 
    median(subset(tmpp_chan, year == 2015)$totalstress_weighted) +
    median(subset(tmpp_chan, year == 2016)$totalstress_weighted)) / 3
#[1] 11.97687 for sonoma

# MENDOCINO
chan_cells <- cells(rr, fb_ext)
tmpp_chan <- tmpp %>% filter(cellID %in% chan_cells)
(median(subset(tmpp_chan, year == 2014)$totalstress_weighted) + 
    median(subset(tmpp_chan, year == 2015)$totalstress_weighted) +
    median(subset(tmpp_chan, year == 2016)$totalstress_weighted)) / 3
#[1] [1] 15.96025 # for mendocino

# All of these can be liberal thresholds. half = conservative. 



# DEF 2 -------------------------------------------------------------------

# OK! repeat for DHD definition -------------------------------------------


# Get yearly stress for blob years
what <- readRDS("out/def2/_1_stress_ts_merged/def2_timeseries_dhds_45dayclim_ens_allyrs.RDS")
wut <- what %>% filter(year == 2014:2016)
stress_df <- wut

# Channel Islands ---------------------------------------------------------

chan_cells <- cells(rr, channel_islands)
tmpp_chan <- wut %>% filter(cellID %in% chan_cells)
#2014
stress_sb <- subset(tmpp_chan, year == 2014 %>% as.character())
cumul_dhd <- stress_sb %>%    # This is for all sites...
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2014)$dhd)
median(subset(tmp, year == 2014)$dhd) #2.195306
quantile(subset(tmp, year == 2014)$dhd)
#> quantile(subset(tmp, year == 2014)$dhd)
#0%        25%        50%        75%       100% 
#0.8936585 1.7470308 2.1953059 2.7433585 4.3195770 
#2015
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2015 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2015)$dhd)
median(subset(tmp, year == 2015)$dhd) #3.393755
quantile(subset(tmp, year == 2015)$dhd)
#> quantile(subset(tmp, year == 2015)$dhd)
#0%        25%        50%        75%       100% 
# 1.567021  2.429978  3.393755  5.722419 10.454625
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2016 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2016)$dhd)
median(subset(tmp, year == 2016)$dhd) #[1] 1.993892
quantile(subset(tmp, year == 2016)$dhd)
#> quantile(subset(tmp, year == 2015)$dhd)
#0%        25%        50%        75%       100% 
#0.9387862 1.6531820 1.9938916 2.2852595 5.1455456 
(2.195306 + 3.393755 + 1.993892) / 3 #2.52 DHDs per year = average stress during a stressful period



# Gaviota -----------------------------------------------------------------

chan_cells <- cells(rr, gaviota)
tmpp_chan <- wut %>% filter(cellID %in% chan_cells)
#2014
stress_sb <- subset(tmpp_chan, year == 2014 %>% as.character())
cumul_dhd <- stress_sb %>%    # This is for all sites...
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2014)$dhd)
median(subset(tmp, year == 2014)$dhd) #4.962002
quantile(subset(tmp, year == 2014)$dhd)
#> quantile(subset(tmp, year == 2014)$dhd)
#0%        25%        50%        75%       100% 
#3.451436 3.841503 4.962002 5.347826 6.888502 
#2015
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2015 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2015)$dhd)
median(subset(tmp, year == 2015)$dhd) #4.823405
quantile(subset(tmp, year == 2015)$dhd)
#> quantile(subset(tmp, year == 2015)$dhd)
#0%        25%        50%        75%       100% 
#2.852400 4.556259 4.823405 5.026141 5.769347 
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2016 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2016)$dhd)
median(subset(tmp, year == 2016)$dhd) #[1] 7.270742
quantile(subset(tmp, year == 2016)$dhd)
#> quantile(subset(tmp, year == 2015)$dhd)
#0%        25%        50%        75%       100% 
#5.113290 6.359944 7.270742 7.988109 9.732564 
(4.962002 + 4.823405 + 7.270742) / 3 #5.68 DHDs per year



# Monterey ----------------------------------------------------------------

chan_cells <- cells(rr, mb_ext)
tmpp_chan <- wut %>% filter(cellID %in% chan_cells)
#2014
stress_sb <- subset(tmpp_chan, year == 2014 %>% as.character())
cumul_dhd <- stress_sb %>%    # This is for all sites...
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2014)$dhd)
median(subset(tmp, year == 2014)$dhd) #2.005892
#2015
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2015 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2015)$dhd)
median(subset(tmp, year == 2015)$dhd) #2.154041
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2016 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2016)$dhd)
median(subset(tmp, year == 2016)$dhd) #[1] 5.148686

(2.005892 + 2.154041 + 5.148686) / 3 #3.1 DHDs per year



# Sonoma ------------------------------------------------------------------

chan_cells <- cells(rr, so_ext)
tmpp_chan <- wut %>% filter(cellID %in% chan_cells)
#2014
stress_sb <- subset(tmpp_chan, year == 2014 %>% as.character())
cumul_dhd <- stress_sb %>%    # This is for all sites...
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2014)$dhd)
median(subset(tmp, year == 2014)$dhd) #3.858042
#2015
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2015 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2015)$dhd)
median(subset(tmp, year == 2015)$dhd) #2.330334
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2016 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2016)$dhd)
median(subset(tmp, year == 2016)$dhd) #[1] 8.94409

(3.858042 + 2.330334 + 8.94409) / 3 #5.044 DHDs per year



# Mendocino ---------------------------------------------------------------


chan_cells <- cells(rr, fb_ext)
tmpp_chan <- wut %>% filter(cellID %in% chan_cells)
#2014
stress_sb <- subset(tmpp_chan, year == 2014 %>% as.character())
cumul_dhd <- stress_sb %>%    # This is for all sites...
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2014)$dhd)
median(subset(tmp, year == 2014)$dhd) #2.520473
#2015
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2015 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2015)$dhd)
median(subset(tmp, year == 2015)$dhd) #2.110847
# Subset to year/time period of interest
stress_sb <- subset(tmpp_chan, year == 2016 %>% as.character())
cumul_dhd <- stress_sb %>%    
  group_by(site) %>% 
  mutate(dhd = sum(stress_degC_above_threshold)) %>% 
  ungroup() %>% 
  data.frame()
tmp <- cumul_dhd %>%
  distinct(cellID, site, dhd, year, .keep_all = TRUE)
hist(subset(tmp, year == 2016)$dhd)
median(subset(tmp, year == 2016)$dhd) #[1] 8.162581

(3.858042 + 2.330334 + 8.94409) / 3 #5.044155 DHDs per year




# Outcome -----------------------------------------------------------------


thresholds <- data.frame(
  Region = c("Channel Islands", "Gaviota", "Monterey", "Sonoma", "Mendocino"),
  Def1_Liberal = c(13.23757, 15.05632, 13.93033, 11.97687, 15.96025),
  Def2_Liberal = c(2.52, 5.68, 3.10, 5.044, 5.044)
)

# Add conservative thresholds (half the liberal values)
thresholds$Def1_Conservative <- thresholds$Def1_Liberal / 2
thresholds$Def2_Conservative <- thresholds$Def2_Liberal / 2

# View table
thresholds

# Liberal thresholds
# Def 1
# Channel Islands = 13.23757
# Sonoma = 11.97687
# Mendocino = 15.96025
# Monterey = 13.93033
# Gaviota = 15.05632
# 
# 
# Def 2
# Channel Islands = 2.52
# Gaviota = 5.68
# Monterey = 3.1
# Sonoma = 5.044
# Mendocino = 5.044

# Cons thresholds are half these. 


