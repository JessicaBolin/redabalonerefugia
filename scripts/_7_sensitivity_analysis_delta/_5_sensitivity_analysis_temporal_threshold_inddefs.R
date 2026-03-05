# Sensitivity analysis
# August 2025
# Jessica Bolin
# Delta change in refugia extent (% of area's grid cells) for each case study region
# Both thresholds (liberal and conservative)
# Individual defintiions 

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
def = "def2"
emplist <- list()

dothething_def1_def2 <- function(area, def) {
  
  df <- data.frame()
  emplist <- list()
  
  if (def == "def1") {
    
  # Read in delta change rasters cons thresh
  farcons <- rast(paste0("out/", def, "/_9_delta_rasts_mp/ens/delta_rast_", area, "_consfar_20702099-19902019.nc"))
  nearcons <- rast(paste0("out/", def, "/_9_delta_rasts_mp/ens/delta_rast_", area, "_consnear_20202049-19902019.nc"))
  
  # Read in delta change rasters lib thresh
  farlib <- rast(paste0("out/", def, "/_9_delta_rasts_mp/ens/delta_rast_", area, "_libfar_20702099-19902019.nc"))
  nearlib <- rast(paste0("out/", def, "/_9_delta_rasts_mp/ens/delta_rast_", area, "_libnear_20202049-19902019.nc"))

  } else if (def == "def2") {
    
    farcons <- rast(paste0("out/", def, "/_8_delta_rasts_mp/ens/", area, "delta_rast_consfar_20702099-19902019.nc"))
    nearcons <- rast(paste0("out/", def, "/_8_delta_rasts_mp/ens/", area, "delta_rast_consnear_20202049-19902019.nc"))
    
    # Read in delta change rasters lib thresh
    farlib <- rast(paste0("out/", def, "/_8_delta_rasts_mp/ens/", area, "delta_rast_libfar_20702099-19902019.nc"))
    nearlib <-  rast(paste0("out/", def, "/_8_delta_rasts_mp/ens/", area, "delta_rast_libnear_20202049-19902019.nc"))
  }
  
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
  df[1, "def"] <- def
  emplist[[area]] <<- df
  
}


# Run function ------------------------------------------------------------

# This applies the above function to each case study area and ensmebled def
# archetype

for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething_def1_def2(i, def = "def1") }
# Rbind output 
bigdf_def1 <- do.call("rbind", emplist)
row.names(bigdf_def1) <- NULL

for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething_def1_def2(i, def = "def2") }
bigdf_def2 <- do.call("rbind", emplist)
row.names(bigdf_def2) <- NULL

# rbind ALL
bigdf_1_2 <- rbind(bigdf_def1, bigdf_def2)


# Other % defs ------------------------------------------------------------


dothething_percdefs <- function(area, def) {
  
  df <- data.frame()
  emplist <- list()
  
    farcons <- rast(paste0("out/", def, "/_7_delta_rasts/ens/delta_rast_95far_20702099-19902019.nc"))
    nearcons <- rast(paste0("out/", def, "/_7_delta_rasts/ens/delta_rast_95near_20202049-19902019.nc"))
    farlib <- rast(paste0("out/", def, "/_7_delta_rasts/ens/delta_rast_50far_20702099-19902019.nc"))
    nearlib <- rast(paste0("out/", def, "/_7_delta_rasts/ens/delta_rast_50near_20202049-19902019.nc"))
  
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
  df[1, "def"] <- def

return(df)
  
}

tmplist <- list()

for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) {  
  for (j in c("def3", "def4", "def5", "def6", "def7", "def8")) {
    tmplist[[length(tmplist) + 1]] <- dothething_percdefs(area = i, def = j) 
    
  } 
}

tmplist
bigdf_percdef <- do.call("rbind", tmplist)
row.names(bigdf_percdef) <- NULL
bigdf_percdef


# Rbind with defs 1 and 2 -------------------------------------------------

completedf <- rbind(bigdf_1_2, bigdf_percdef)
completedf

# Write csv ---------------------------------------------------------------

write.csv(completedf, "out/sensitivity_analysis/_2_deltachange/delta_sensitivity_meansd_inddefs.csv")



# ggplot - mean ------------------------------------------------------------------

# Reshape for both conservative and liberal thresholds
bigdf_long <- completedf %>%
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
   # definition = fct_recode(def,
   #                         "Definition 1" = "def1",
   #                         "Definition 2" = "def2"),
    area = factor(area, levels = c(
      "mendocino",
      "sonoma",
      "monterey",
      "gaviota",
      "channel_islands")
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
  facet_grid(def ~ threshold, scales = "free_y") +
  labs(
    x = "Area",
    y = "Delta Mean (% of all grid cells)",
    fill = "Time Period",
    title = "Delta % of all grid cells within case study area",
    subtitle = "Faceted by temporal threshold to define refugia and definition"
  ) +
  theme_bw() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text.y = element_text(face = "bold", size = 12),
        strip.text.x = element_text(face = "bold", size = 12),
        axis.text.x.bottom = element_text(face = "bold", size = 8)
  )

g

ggsave(g, filename = "out/sensitivity_analysis/_2_deltachange/inddefs_mean_freey.png")



# Fixed y axis

# Plot: archetypes (rows) × thresholds (columns)
g <- ggplot(bigdf_long, aes(x = area, y = delta_mean, fill = timeperiod)) +
  geom_errorbar(
    aes(ymin = delta_mean - delta_sd, ymax = delta_mean + delta_sd),
    position = position_dodge(width = 0.9),
    width = 0.2) +
  geom_col(position = position_dodge()) +
  geom_hline(yintercept = 0, color = "black", lty = "dashed") +  
  facet_grid(def ~ threshold, scales = "free_y") +
  labs(
    x = "Area",
    y = "Delta Mean (% of all grid cells)",
    fill = "Time Period",
    title = "Delta % of all grid cells within case study area",
    subtitle = "Faceted by temporal threshold to define refugia and definition"
  ) +
  theme_bw() + 
  ylim(-150, 150) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text.y = element_text(face = "bold", size = 12),
        strip.text.x = element_text(face = "bold", size = 12),
        axis.text.x.bottom = element_text(face = "bold", size = 8)
  )

g

ggsave(g, filename = "out/sensitivity_analysis/_2_deltachange/inddefs_mean_standardisedy.png")
