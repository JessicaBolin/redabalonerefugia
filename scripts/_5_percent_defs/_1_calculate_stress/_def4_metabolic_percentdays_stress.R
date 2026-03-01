# Jessica Bolin
# Nov 24, APr 25
# Refugia Def #4
# Based on Duncan et al. 2023
# Temperature and O2 interaction
# Survival and metabolic rate for adults

# Refugia definition comes from.... 
# When abalone in:
#  (i) normoxic conditions (i.e., 21 kPa) experience temperatures between 16–20˚C, OR
#  (ii) hypoxic conditions (i.e., 10.5 kPa) experience temperatures between 7–11˚C). 
# NOTE - 5.6 kPA (2mgL) at 18˚C is widely used threshold for hypoxia

# So what I've done... 
# I have coded up the two temp/kPa curves from Duncan et al.
# I have interpolated these (beta function) to create a range of curves between 4-21 kPa (i.e., range of my observed O2 values)
# The beta function uses a smooth decay after the Topt 
# I have then found the optimum temperature (i.e., when AMI = ~1)
# I find the temperature where AMI = 0.8 AFTER the Topt. This is my threshold for defining refugia
# So refugia = when temperatures fall in the range of temps above 0.8 for the kpa value


# #1. Percentage of days satisfying conditions in each grid cell for each year in the 
# study period


# NOTE- there are NAs in GFDL for 2080 (and others). Fix this. 

# Dataframe of refugia definition -----------------------------------------

df <- read.csv("scripts/_4_metabolic/_0_generate_curves/tempkpacurves.csv")
df <- df %>% dplyr::select(-c("X", "ami_norm80", "ami_norm"))
#df
# So refugia = anything between topt and temp_80
df$window <- df$temp_80 - df$topt
df$window %>% unique
df

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
#refugia_out_wd
emptyrast <- emptyrast_100

tempfiles = list.files(hist_roms_wd, full.names = T, pattern = "temp")
o2files = list.files(hist_roms_wd, full.names = T, pattern = "oxygen")


# Function ---------------------------------------------------------------
# 
model = "ens"
yr = 2020:2100
i = 1


percentdays <- function(yr, # Range of years to process
                        model) { 
  
  model2 <- model 
  listy <- list() #empty list
  
  for (i in 1:length(yr)) {
    
    # Read in data
    temp <- tempfiles[grep(yr[i], tempfiles)]  #read in year of interest from ROMS
    temp <- temp[grep(model2, temp)] %>% readRDS()
    if ("var" %in% names(temp)) { #rename column if temp column is called var
      temp <- temp %>% dplyr::rename(., temp = var)
    }
    
    o2 <- o2files[grep(yr[i], o2files)]  #read in year of interest from ROMS
    o2 <- o2[grep(model2, o2)] %>% readRDS()
    if ("var" %in% names(o2)) { #rename column if temp column is called var
      o2 <- o2 %>% dplyr::rename(., o2 = var)
    }
    
    # Convert oxygen to mg/L (raw units in mmol-m3)
    o2$o2_mgL <- conv_O2_mg_per_L(o2$o2)
    # Convert oxygen to kPA
    o2$kPa <- rMR::DO.unit.convert(x = o2$o2_mgL,
                                   DO.units.in = "mg/L", #Units in
                                   DO.units.out = "PP", # Partial pressure (kPa)
                                   bar.units.in = "kPa", #Atmosphere measured in kPa
                                   bar.press = 101.3, #1 atmosphere at sea level
                                   temp.C = temp$temp, #temperature-adjusted
                                   salinity = 35) #Average global salinity 
    
    all <- left_join(temp, o2)    
    
    all$refugia <- NA
    # Ensure kPa in both data frames are the same type (e.g., round or floor if necessary)
    all$kPa_rounded <- round(all$kPa)
    
    # Problem is that KPA is named the same in both dfs but represent different things
    df2 <- df %>% 
      dplyr::rename(kPa_rounded = kpa)
    
   # head(all);  head(df2)
    # Join with df by kPa

  # So for each kpa_empirical, I wan tto match it with kPa_rounded
  all_with_thresholds <- all %>%
     left_join(df2, by = c("kPa_rounded"))
    
    # all_with_thresholds <- all %>%
    #   left_join(df, by = c("kPa_rounded" = "kpa_empirical"))
    #all_with_thresholds
    
    # Apply refugia rule!
    all_with_thresholds2 <- all_with_thresholds %>%
      mutate(refugia = ifelse(temp >= temp_80, 1, 0))
    
   # head(all_with_thresholds2)

    #    all_with_thresholds[all_with_thresholds$refugia == 1 ,]
    
    yeary <- all_with_thresholds2$year %>% unique() #year
    dayinyear <- seas::year.length(yeary) #number of days in a year
    
    lats <- yFromCell(emptyrast, all_with_thresholds2$cellID) # Isolate latitude of cell from cell ID
    all_with_thresholds2$lat <- lats
    
    # df of cell ID, number of refugia days according to def, and % coverage
    sums <- all_with_thresholds2 %>% 
      group_by(cellID) %>% 
      summarise(refugiadays = sum(refugia)) %>%  #number of days below 18C
      mutate(percent = refugiadays/dayinyear*100, #As above, but % 
             year = yeary) %>% 
      data.frame 
   # sums # there are NAs 

    listy[[i]] <- sums 
    print(yr[i])
  }
  
  # This is the big df for each grid cell, for each year, with % coverage
  biglist <- do.call(rbind, listy) 
  saveRDS(biglist, 
          paste0(refugia_out_wd, 
                 "/def4/_1_percent_days/", model2, "_percent_days_80AMI_allyrs.RDS"))
  
}

# Run function ------------------------------------------------------------

#tic(); percentdays(yr = 1990:2100, model = "ens"); toc() #52 sec
percentdays(yr = 1990:2100, model = "gfdltv") %>% suppressMessages()
percentdays(yr = 1990:2100, model = "hadtv")
percentdays(yr = 1990:2100, model = "ipsltv")

#test <- readRDS("out/def4/_1_percent_days/ens_percent_days_75AMI_allyrs.RDS")
#head(test)
test <- readRDS("out/def4/_1_percent_days/ens_percent_days_80AMI_allyrs.RDS")
head(test)
