# This uses the curves from Fig 5b in Duncan et al 2023 Nat Comm
# Uses empirical estimates for Topt and Tmax for both kPa curves, and linearlly
# interplates them to create more curves for kPa units ranging from 4-21 kPa 
# (to reflect the range of kPa observed in the ROMS dataset). 

# Jessica Bolin (with the help of chatGPT)
# April 2025
# Outputs csv of optimum temp for each kPa unit from 4-21. 

# Normoxia      20 kpa    100% 
# Mild hypoxia  10        50%
# Moderate      6.8       30%
# Hypoxia       5.6       LOW
# Anoxia        1-2       0%

library(dplyr)
library(tidyr)
library(ggplot2)
source("scripts/_4_metabolic/_0_generate_curves/_0a_generate_abalone_data.R")

# Set up variables --------------------------------------------------------

temps_full <- 0:34 # Temp range for all curves
#kpa_seq <- seq(10.5, 21, by = 1) # Sequence of kPa 
kpa_seq <- seq(2, 21, by = 1) # Sequence of kPa 


# Extend curves to full temp range ----------------------------------------

# Join AMI frm original data based on matching tmeps, adds the kpa value,
# and fills in missing values with 0 
extend_curve <- function(df, kpa_val) {
  full <- data.frame(temp = temps_full) %>%
    left_join(df %>% dplyr::select(temp, ami_norm), by = "temp") %>%
    mutate(kpa = kpa_val,
           ami_norm = ifelse(is.na(ami_norm), 0, ami_norm))
  return(full)
}

curve_10.5 <- extend_curve(oxy_50_abalone, 10.5)
curve_21   <- extend_curve(oxy_100_abalone, 21)
combined_data <- bind_rows(curve_10.5, curve_21)
combined_data


# Reshape into wide format ------------------------------------------------

data_wide <- combined_data %>%
  dplyr::select(temp, kpa, ami_norm) %>%
  pivot_wider(names_from = kpa, 
              values_from = ami_norm, 
              names_prefix = "kpa_")
data_wide


# Smooth taper ------------------------------------------------------------

#applies smooth decay to AMI between Topt and Tmax (taper to 0)

smooth_taper <- function(temp, ami, Topt, Tmax) {
  tapered <- ami
  taper_zone <- temp > Topt & temp <= Tmax # temp where tapering should happen (between Topt and Tmax)
  tapered[taper_zone] <- ami[taper_zone]*(1-(temp[taper_zone]-Topt)/(Tmax-Topt)) 
  # For temperatures in the taper zone, AMI is multiplied by factor that decreases 
  # linearly as the temperature increases from Topt to Tmax.
  tapered[temp > Tmax] <- 0 #After Tmax, AMI is 0 
  return(tapered)
}


# Interpolate curves and taper --------------------------------------------

interpolate_curves <- function(data_wide, kpa_seq) {
  results <- list()
  
  for (k in kpa_seq) { 
    
    # Interpolation weight (w) which determines how much influence each of the 
    # two curves (10.5 and 21 kPa) will have for the current kpa value.
    w <- (k - 10.5) / (21 - 10.5)
    
    # These values are linearly interpolated for each kpa in kpa_seq based 
    # on the weight w.
    Topt_k <- (1 - w) * 9 + w * 18
    Tmax_k <- (1 - w) * 24 + w * 34
    
    # Interpolate AMI values (weighted average of values from the 2 curves (10.5 and 21 kPa))
    ami_k <- (1 - w) * data_wide$kpa_10.5 + w * data_wide$kpa_21
  
    
    # Apply smooth taper from Topt to Tmax
    ami_k_tapered <- smooth_taper(data_wide$temp, ami_k, Topt_k, Tmax_k)
    # Rescale each interpolated curve so its max value = 1
    ami_k_tapered <- ami_k_tapered / max(ami_k_tapered, na.rm = TRUE)
    
    df_k <- data.frame(temp = data_wide$temp, 
                       kpa = k,
                       ami_norm = ami_k_tapered)
    
    results[[as.character(k)]] <- df_k
  }
  
  bind_rows(results)
}

# Run interpolation
interp_data <- interpolate_curves(data_wide, kpa_seq)

# This tells me the temp closest to 0.75 value AMI
# So this tells me I bound my refugia calculation by 
# refugia = when the temp is between 

# WHAT I need to do tomororw
# I deifne refugia window as between AMI 0.75-1
# And so the temps within this 0.75-1 window for each unit of KPA need
# to correspond to the actual observed temp and KPA for it to be considered redugia.
# A AMI of 0 = complete collapse of metabolic index and metabolism operating in oxygen deficit,
# leading to death.
# An AMI of 1 = 

# Plot --------------------------------------------------------------------

ggplot(interp_data, aes(x = temp, 
                        y = ami_norm, 
                        color = factor(kpa), 
                        group = kpa)) +
  geom_line(size = 1) +
  scale_color_viridis_d(name = "O₂ (kPa)") +
  labs(
    title = "Smoothed Metabolic Index Curves for Red Abalone (No Step)",
    x = "Temperature (°C)",
    y = "Normalized Metabolic Index"
  ) +
  theme_grey() +
  theme(
    panel.grid.major = element_line(color = "grey80", size = 0.5),
    panel.grid.minor = element_line(color = "grey90", size = 0.25),
    panel.background = element_rect(fill = "white"))


# Find Opt and 75% threshold ----------------------------------------------------

topt_by_kpa <- interp_data %>%
  group_by(kpa) %>%
  filter(ami_norm == max(ami_norm)) %>%
  dplyr::select(kpa, temp, ami_norm) %>% 
  data.frame %>% 
  dplyr::rename(topt = temp)
topt_by_kpa

# Now I want to find the temperature corresponding to 0.75 AMI that occurs
# after the optimum
interp_with_topt <- interp_data %>%
  left_join(topt_by_kpa, by = "kpa", suffix = c("", "_opt")) 
# Filter for temps AFTER the optimum, and AMI <= 0.75
upper_limit_075 <- interp_with_topt %>%
  filter(temp > topt & ami_norm <= 0.8) %>%
  group_by(kpa) %>%
  slice_min(temp, with_ties = FALSE) %>%  # Get the lowest temp after topt where AMI <= 0.75
  ungroup() %>%
  dplyr::select(kpa, temp, ami_norm) %>% 
  dplyr::rename(ami_norm80 = ami_norm, 
                temp_80 = temp)
upper_limit_075 #this represents the temperature that corresponds to the 0.8
# AMI AFTER the optimum temperature

kpacurves <- left_join(upper_limit_075, topt_by_kpa) 
  

# Write to wd --------------------------------------------------------------

head(kpacurves)


write.csv(kpacurves, 
          "scripts/_4_metabolic/_0_generate_curves/tempkpacurves.csv")

read.csv("scripts/_4_metabolic/_0_generate_curves/tempkpacurves.csv") %>% head(30)



