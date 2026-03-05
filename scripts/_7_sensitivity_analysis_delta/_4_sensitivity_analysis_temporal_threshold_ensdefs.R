# Sensitivity analysis
# Jessica Bolin
# Delta change in refugia extent (% of area's grid cells) for each case study region
# Both thresholds (liberal and conservative)
# Ensembled

# Dependencies ------------------------------------------------------------

# Create table of 50 and 95% mean and STD DEV for delta/change in persistence
source("scripts/_helpers.R")

# Generate empty dataframe
df <- data.frame()

# Function 1 --------------------------------------------------------------

# This function reads in delta change rasts for both thresholds, and 
# crops them to study area extent, and calculates the mean and std. dev. of 
# the delta change values across all grid cells 

area  = "channel_islands"
what = "optperf"

dothething <- function(area, what) {
  
  df <- data.frame()
  emplist <- list()

  # Read in delta change rasters cons thresh
  farcons <- rast(paste0("out/_ens/_3_delta_rasts/", what, "_", area, "_cons_far_20702099-19902019.nc"))
  nearcons <- rast(paste0("out/_ens/_3_delta_rasts/", what, "_", area, "_cons_near_20202049-19902019.nc"))
  
  # Read in delta change rasters lib thresh
  farlib <- rast(paste0("out/_ens/_3_delta_rasts/", what, "_", area, "_lib_far_20702099-19902019.nc"))
  nearlib <- rast(paste0("out/_ens/_3_delta_rasts/", what, "_", area, "_lib_near_20202049-19902019.nc"))
  
  # Crop to study area
  if (area == "state") { 
    farcons_cr <- crop(farcons, ext(-126, -116.5, 32.5, 42))  
    nearcons_cr <- crop(nearcons, ext(-126, -116.5, 32.5, 42))  
    farlib_cr <- crop(farlib, ext(-126, -116.5, 32.5, 42))  
    nearlib_cr <- crop(nearlib, ext(-126, -116.5, 32.5, 42)) } 

  if (area == "monterey") { 
    farcons_cr <- crop(farcons, ext(-122.1, -121.75, 36.23, 36.65))  
    nearcons_cr <- crop(nearcons, ext(-122.1, -121.75, 36.23, 36.65))  
    farlib_cr <- crop(farlib, ext(-122.1, -121.75, 36.23, 36.65))  
    nearlib_cr <- crop(nearlib, ext(-122.1, -121.75, 36.23, 36.65)) } 
    
  if (area == "sonoma") { 
    farcons_cr <- crop(farcons, so_ext)  
    nearcons_cr <- crop(nearcons, so_ext) 
    farlib_cr <- crop(farlib, so_ext)  
    nearlib_cr <- crop(nearlib, so_ext) } 

  if (area == "mendocino") { 
    farcons_cr <- crop(farcons, fb_ext)  
    nearcons_cr <- crop(nearcons, fb_ext) 
    farlib_cr <- crop(farlib, fb_ext)  
    nearlib_cr <- crop(nearlib, fb_ext) } 
  
  if (area == "channel_islands") { 
    farcons_cr <- crop(farcons, channel_islands)  
    nearcons_cr <- crop(nearcons, channel_islands) 
    farlib_cr <- crop(farlib, channel_islands)  
    nearlib_cr <- crop(nearlib, channel_islands) } 
  
  if (area == "gaviota") { 
    farcons_cr <- crop(farcons, ext(-120.5, -120, 34.35, 34.53))  
    nearcons_cr <- crop(nearcons, ext(-120.5, -120, 34.35, 34.53)) 
    farlib_cr <- crop(farlib, ext(-120.5, -120, 34.35, 34.53))  
    nearlib_cr <- crop(nearlib, ext(-120.5, -120, 34.35, 34.53)) } 
  
  # Calculate mean and sd of all grid cells in rasters
  farcons_cr_mean <- values(farcons_cr)[!is.nan(values(farcons_cr))] %>% mean
  farcons_cr_sd <- values(farcons_cr)[!is.nan(values(farcons_cr))] %>% sd
  nearcons_cr_mean <- values(nearcons_cr)[!is.nan(values(nearcons_cr))] %>% mean
  nearcons_cr_sd <- values(nearcons_cr)[!is.nan(values(nearcons_cr))] %>% sd
  farlib_cr_mean <- values(farlib_cr)[!is.nan(values(farlib_cr))] %>% mean
  farlib_cr_sd <- values(farlib_cr)[!is.nan(values(farlib_cr))] %>% sd
  nearlib_cr_mean <- values(nearlib_cr)[!is.nan(values(nearlib_cr))] %>% mean
  nearlib_cr_sd <- values(nearlib_cr)[!is.nan(values(nearlib_cr))] %>% sd
  
  # Add values to dataframe
  df[1, "area"] <- area
  df[1, "farcons_mean"] <- farcons_cr_mean
  df[1, "farcons_sd"] <- farcons_cr_sd
  df[1, "nearcons_mean"] <- nearcons_cr_mean
  df[1, "nearcons_sd"] <- nearcons_cr_sd
  df[1, "farlib_mean"] <- farlib_cr_mean
  df[1, "farlib_sd"] <- farlib_cr_sd
  df[1, "nearlib_mean"] <- nearlib_cr_mean
  df[1, "nearlib_sd"] <- nearlib_cr_sd
  df[1, "archetype"] <- what
  emplist[[area]] <<- df
  
}


# Run function ------------------------------------------------------------

# This applies the above function to each case study area and ensmebled def
# archetype

# _all_defs 
for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething(i, what = "alldefs") 
  }
# Rbind output 
bigdf_alldefs <- do.call("rbind", emplist)
row.names(bigdf_alldefs) <- NULL

for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething(i, what = "thermal") 
  }
bigdf_thermal <- do.call("rbind", emplist)
row.names(bigdf_thermal) <- NULL

for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething(i, what = "optperf") }
bigdf_optperf <- do.call("rbind", emplist)
row.names(bigdf_optperf) <- NULL

# rbind ALL
bigdf <- rbind(bigdf_alldefs, bigdf_thermal, bigdf_optperf)
bigdf

# Write csv ---------------------------------------------------------------

write.csv(bigdf, "out/sensitivity_analysis/_2_deltachange/delta_sensitivity_meansd_ens.csv")
#bigdf <- read.csv("out/sensitivity_analysis/delta_sensitivity_meansd_ens.csv")

# ggplot - mean ------------------------------------------------------------------

# Reshape for both conservative and liberal thresholds

bigdf_long <- bigdf %>%
  pivot_longer(
    cols = c(farcons_mean, nearcons_mean, farlib_mean, nearlib_mean),
    names_to = "metric",
    values_to = "delta_mean"
  ) %>%
  mutate(
    threshold = case_when(
      str_detect(metric, "cons") ~ "Conservative",
      str_detect(metric, "lib") ~ "Liberal"),
    timeperiod = case_when(
      str_detect(metric, "far") ~ "Far",
      str_detect(metric, "near") ~ "Near"),
    archetype = fct_recode(archetype,
                           "All definitions" = "alldefs",
                           "Thermal defs" = "thermal",
                           "Growth defs" = "optperf"),
    area = factor(area, levels = c(
      "mendocino",
      "sonoma",
      "monterey",
      "gaviota",
      "channel_islands"
   )
      )
    ) %>% 
  mutate(
    delta_sd = case_when(
      threshold == "Liberal" & timeperiod == "Far"  ~ farlib_sd,
      threshold == "Liberal" & timeperiod == "Near" ~ nearlib_sd,
      threshold == "Conservative" & timeperiod == "Far"  ~ farcons_sd,
      threshold == "Conservative" & timeperiod == "Near" ~ nearcons_sd,
      TRUE ~ NA_real_
    )
  ) 
  
# Plot: archetypes (rows) × thresholds (columns)
g <- ggplot(bigdf_long, aes(x = area, y = delta_mean, fill = timeperiod)) +
  geom_errorbar(
    aes(ymin = delta_mean - delta_sd, ymax = delta_mean + delta_sd),
    position = position_dodge(width = 0.9),
    width = 0.2) +
  geom_col(position = position_dodge()) +
  geom_hline(yintercept = 0, color = "black", lty = "dashed") +  
  facet_grid(archetype ~ threshold) +
  labs(
    x = "Area",
    y = "Delta Mean (% of all grid cells)",
    fill = "Time Period",
    title = "Delta % of all grid cells within case study area",
    subtitle = "Faceted by temporal threshold to define refugia and def. archetype"
  ) +
  theme_bw() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text.y = element_text(face = "bold", size = 12),
        strip.text.x = element_text(face = "bold", size = 12),
        axis.text.x.bottom = element_text(face = "bold", size = 8)
  )

g

ggsave(g, filename = "out/sensitivity_analysis/_2_deltachange/ensembled_archetypes_mean.png")




