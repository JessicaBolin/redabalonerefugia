# Script re Nerea comment to get the number/% of pixels of each case study area
# for each refugia persistence band to be transparent for the sensitivity analysis

# So for each area, I want
# - % of pixels within each of the 5 refugia persistence bands
# for both, near term, long term,
# for lib, cons
# and for all refugia archetypes (all, growth, thermal)


# Dependencies ------------------------------------------------------------

library(terra)
library(tidyverse)

# Working dirctory where persistence rasters live
wd = "out/_ens/_2_persistence_rasts"

# area = "channel_islands"
# type = "alldefs_"
# thresh = "cons"
# timeper = "1990-2019"


# Function ----------------------------------------------------------------

runme <- function(area, type, thresh, timeper) {
  
  tt <- rast(paste0(wd, "/", type, area, "_", thresh, "_", timeper, ".nc"))
  #plot(tt)
  
  vals <- values(tt, na.rm = TRUE)
  percent_0_20 <- sum(vals >= 0 & vals <= 19.9) / length(vals) * 100
  ncells_020 <- sum(vals >= 0 & vals <= 19.9)
  percent_20_40 <- sum(vals >= 20 & vals <= 39.9) / length(vals) * 100
  ncells_2040 <- sum(vals >= 20 & vals <= 39.9)
  percent_40_60 <- sum(vals >= 40 & vals <= 59.9) / length(vals) * 100
  ncells_4060 <- sum(vals >= 40 & vals <= 59.9)
  percent_60_80 <- sum(vals >= 60 & vals <= 79.9) / length(vals) * 100
  ncells_6080 <- sum(vals >= 60 & vals <= 79.9)
  percent_80_100 <- sum(vals >= 80 & vals <= 99.9) / length(vals) * 100
  ncells_80100 <- sum(vals >= 80 & vals <= 99.9)
  
  df <- data.frame()
  df[1, "area"] <- area
  df[1, "threshold"] <- thresh
  df[1, "type"] <- type
  df[1, "time"] <- timeper
  df[1, "0-20%"] <- percent_0_20
  df[1, "no_cell_0-20"] <- ncells_020
  df[1, "20-40%"] <- percent_20_40
  df[1, "no_cell_20-40"] <- ncells_2040
  df[1, "40-60%"] <- percent_40_60
  df[1, "no_cell_40-60"] <- ncells_4060
  df[1, "60-80%"] <- percent_60_80
  df[1, "no_cell_60-80"] <- ncells_6080
  df[1, "80-100%"] <- percent_80_100
  df[1, "no_cell_80-100"] <- ncells_80100
  #df
  
  #df$`80-100%` + df$`60-80%` + df$`40-60%` + df$`20-40%` + df$`0-20%`
  
  return(df)
}


# Run function ------------------------------------------------------------

tmplist <- list()

for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) {  
  for (j in c("cons", "lib")) {  
    for (k in c("alldefs_", "optperf_", "thermal_")) {  
      for (l in c("2020-2049", "2070-2099")) {  
        tmplist[[length(tmplist) + 1]]  <- runme(area = i,
                                                 type = k, 
                                                 thresh = j, 
                                                 timeper = l)
        print(paste0(i, "_", j, "_", k, "_", l))
      }
    }
  }
}

tmp <- do.call("rbind", tmplist)      

tmp <- tmp %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))


# Save --------------------------------------------------------------------

tmp %>% filter(type == "alldefs_") %>% write.csv(., file = "out/sensitivity_analysis/_1_pixels/alldefs.csv")
tmp %>% filter(type == "optperf_") %>% write.csv(., file = "out/sensitivity_analysis/_1_pixels/optperf.csv")
tmp %>% filter(type == "thermal_") %>% write.csv(., file = "out/sensitivity_analysis/_1_pixels/thermal.csv")
