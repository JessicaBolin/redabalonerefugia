# Jessica Bolin
# May 2025
# All code below corresponds to definitions 3-8 (i.e., definitions that use
# a percent threshold to define refugia, so not defs 1 or 2)
# Run functions to create:
# (i) stress rasters (% days refugia conditions are met)    5 MIN     esm = 4
# (ii) stress maps                                         10 MIN     esm = ens
# (iii) refugia rasters (0/1)                               3 MIN     esm = 4
# (iv) refugia maps                                   1 HR 13 MIN     esm = ens
# (v) persistence rasters (%)                             2.5 MIN     esm = 4
# (vi) persistence maps                                   2.5 MIN     esm = 4
# (vii) delta rasters (% change from 1990-2019)            20 SEC     esm = 4
# (viii) delta maps                                         1 MIN     esm = ens
# (viii) time series of stress per year                   1.5 MIN     esm = 4
# (viiii) time series of refugia per year                   3 MIN     esm = 4




# Stress rasters -------------------------------------------------------------

source("scripts/refugia_functions/percent_days_rasts.R")
# Percent of year classed as stressful
tic(); for (i in c("def3", "def4", "def5", "def6", "def7", "def8")) {
  perc_rasts(def = i)
}; toc() # ~5 min

rm(list = ls(all.names = TRUE)) 
gc() 


# Stress viz --------------------------------------------------------------

# This uses parallel and runs the function upon source. Uses 14 workers. 
source("scripts/refugia_functions/percent_days_viz_parallel.R") #~10 min
plan(multisession, workers = 14); plan()
future_pwalk(param_grid, ~state_map(yr = ..1, model = ..2, area = ..3, 
                                    def = ..4, extents = extents_list)) #10 min
plan(sequential); plan()

rm(list = ls(all.names = TRUE)) 
gc() 


# Refugia rasts -----------------------------------------------------------

source("scripts/refugia_functions/refugia_rasts.R")
tic(); for (i in c("def4", "def3", "def5", "def6", "def7", "def8")) {
  generate_refugia_rasters(def = i) 
  }; toc() # 3 min
rm(list = ls(all.names = TRUE)) 
gc() 


# Refugia viz -------------------------------------------------------------

source("scripts/refugia_functions/refugia_viz.R")
tic(); for (j in c(#"sonoma", "mendocino", "monterey", 
                   "channel_islands", "gaviota")) { 
  for (k in c("ens")) { 
    for (l in c(50, 95)) {
      for (m in c("def3", "def4", "def5", "def6", "def7", "def8")) {
        viz_refugia(thresh = l, yr = 1990:2100, model = k, area = j, def = m)
        print(paste0("Done: ", j, " ", k, " ", l))
      } } }
}; toc(); pushoverr::pushover(message = "BACK TO WORK") #1 hour 13 min :( 
rm(list = ls(all.names = TRUE)) 
gc() 

# Persistence rasts -------------------------------------------------------

source("scripts/refugia_functions/persist_rasts.R")

tic(); for (k in c("ens", "gfdltv", "ipsltv", "hadtv")) {
  for (i in c(95, 50)) {
    for (j in c("def3", "def4", "def5", "def6", "def7", "def8")) {
      persist(model = k, yr_range = 1990:2019, persist_thresh = i, def = j) 
      persist(model = k, yr_range = 2020:2049, persist_thresh = i, def = j) 
      persist(model = k, yr_range = 2070:2099, persist_thresh = i, def = j) 
    } 
  }
}; toc(); pushoverr::pushover(message = "BACK TO WORK", sound = "bike") # ~2.5 min
rm(list = ls(all.names = TRUE)) 
gc() 


# Persistence viz ---------------------------------------------------------

source("scripts/refugia_functions/persistence_viz.R")

tic(); for (j in c("sonoma", "mendocino", "monterey", 
                   "channel_islands", "gaviota")) {
  for (k in c("ens")) {
    for (l in c(50, 95)) {
      for (m in c("def3", "def4", "def5", "def6", "def7", "def8")) {
        viz_persist(thresh = l, yr_range = 1990:2019, model = k, area = j, def = m)
        viz_persist(thresh = l, yr_range = 2020:2049, model = k, area = j, def = m)
        viz_persist(thresh = l, yr_range = 2070:2099, model = k, area = j, def = m)
        print(paste0("Done: ", m, " | Threshold ", l, " | Area: ", j))
      }
    } 
  }
}; toc(); pushoverr::pushover(message = "BACK TO WORK", sound = "bike") # ~2.5 min

#rm(list = ls(all.names = TRUE)) 

tic(); for (k in c("ens")) { 
  for (l in c(50, 95)) {
    for (m in c("def3" 
      #"def4" 
      )) { #, "def5", "def6", "def7", "def8")) {
      viz_persist_state(thresh = l, yr = 1990:2009, model = k, def = m)
      viz_persist_state(thresh = l, yr = 2020:2049, model = k, def = m)
      viz_persist_state(thresh = l, yr = 2070:2099, model = k, def = m)
      print(paste0("Done: Threshold ", l, " | Model: ", k))
    }
  } 
}; toc() #5 seconds for two thresholds, ens, state

rm(list = ls(all.names = TRUE)) 


# Delta rasters -----------------------------------------------------------

source("scripts/refugia_functions/delta_rast.R")

tic(); for (k in c("ens", "gfdltv", "hadtv", "ipsltv")) {
  for (l in c("50", "95")) {
    for (m in c("def3", "def4", "def5", "def6", "def7", "def8")) {
      deltarast(model = k, thresh = l, def = m) 
    }
  }
}; toc() #30 sec

rm(list = ls(all.names = TRUE)); gc() 


# Delta viz ---------------------------------------------------------------

source("scripts/refugia_functions/delta_viz.R")

tic(); for (j in c("monterey", "channel_islands", "sonoma", "mendocino",
                   "gaviota")) {
  for (l in c("50", "95")) {
    for (m in c("def3", "def4", "def5", "def6", "def7", "def8")) {
    delta_viz(model = "ens", area = j, thresh = l, def = m, suffix = "far_20702099-19902019")
    delta_viz(model = "ens", area = j, thresh = l, def = m, suffix = "mid_20702099-20202049") 
    delta_viz(model = "ens", area = j, thresh = l, def = m, suffix = "near_20202049-19902019") 
    }
  }
}; toc() #5 min


tic(); for (l in c("50", "95")) {
    for (m in c("def3", "def4", "def5", "def6", "def7", "def8")) {
      delta_viz_state(model = "ens", thresh = l, def = m, suffix = "far_20702099-19902019")
      delta_viz_state(model = "ens", thresh = l, def = m, suffix = "mid_20702099-20202049") 
      delta_viz_state(model = "ens", thresh = l, def = m, suffix = "near_20202049-19902019") 
    }
  }; toc() #30 sec


rm(list = ls(all.names = TRUE)) 
gc() 


# Stress time series ------------------------------------------------------

source("scripts/refugia_functions/percent_days_ts.R")

tic(); for (k in c("monterey", "channel_islands", "sonoma", "mendocino",
                   "gaviota", "state")) {
  for (m in c("def3", "def4", "def5", "def6", "def7", "def8")) {
    percentdays_ts(area = k, def = m)
  }
}; toc(); pushoverr::pushover(message = "BACK TO WORK", sound = "bike") #1.5 min
rm(list = ls(all.names = TRUE)) 
gc() 


# Proportion of time refugia met time series ------------------------------

# DEPDNENT ON TIME THRESHOLD USED (e.g., 50 or 95%)
source("scripts/refugia_functions/refugia_prop_ts.R")

tic(); for (k in c("monterey", "channel_islands", "sonoma", "mendocino",
                   "gaviota", "state")) {
  for (m in c("def3", "def4", "def5", "def6", "def7", "def8")) {
    for (l in c(50, 95)) {
      refugia_ts(area = k, persist_thresh = l, def = m)
    }
  }
}; toc(); pushoverr::pushover(message = "BACK TO WORK", sound = "bike") #3 min
rm(list = ls(all.names = TRUE)) 
gc() 
