# Generate table of refugia lost/gained for each time period and location
# Near term, long term (compared to 1990-2019 historical baseline)
# 5 locations
# CONS THRESHOLD

# Author: Jessica Bolin
# Created: July 25, udpated October 25
# Outputs .png and .csv table of mean and sd delta for each case study area and


# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
df <- data.frame(area = NA, near_delta = NA, near_delta_sd = NA, 
                 far_delta = NA, far_delta_sd = NA)

emplist <- list()


# Ensembled defs ----------------------------------------------------------

thresh = "lib"
what = "thermal"
area = "gaviota"

dothething <- function(area, what, thresh) {
  
  far_cr <- rast(paste0("out/_ens/_3_delta_rasts/", what, "_", area, "_", thresh, "_far_20702099-19902019.nc"))
  near_cr <-  rast(paste0("out/_ens/_3_delta_rasts/", what, "_", area, "_", thresh, "_near_20202049-19902019.nc"))
  
  val1 <- values(far_cr)[!is.nan(values(far_cr))] %>% mean
  val1_sd <- values(far_cr)[!is.nan(values(far_cr))] %>% sd
  val2 <- values(near_cr)[!is.nan(values(near_cr))] %>% mean
  val2_sd <- values(near_cr)[!is.nan(values(near_cr))] %>% sd
  
  df[1, "area"] <- area
  df[1, "near_delta"] <- val2
  df[1, "far_delta"] <- val1
  df[1, "far_delta_sd"] <- val1_sd
  df[1, "near_delta_sd"] <- val2_sd
  
  emplist[[area]] <<- df
  
}


# Run function - all defs -------------------------------------------------

emplisty <- list()
# _all_defs 
for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething(area = i, what = "alldefs", thresh = "cons") }
emplist

# Rbind and plot
bigdf <- do.call("rbind", emplist)
row.names(bigdf) <- NULL
bigdf$archetype = "_all_defs"
emplisty[[1]] <- bigdf

# Plot
bigdf_long <- bigdf %>%
  pivot_longer(
    cols = c(near_delta, far_delta),
    names_to = "distance",
    values_to = "delta_mean"
  ) %>%
  mutate(delta_sd = ifelse(distance == "near_delta", near_delta_sd, far_delta_sd))

# Plot with SD error bars
g1 <- ggplot(bigdf_long, aes(x = area, y = delta_mean, fill = distance)) +
  geom_errorbar(
    aes(ymin = delta_mean - delta_sd, ymax = -0.1),
    position = position_dodge(width = 0.9),
    width = 0.2) +
  geom_col(position = position_dodge(width = 0.9)) +
  labs(x = "Area", y = "Delta (mean ± SD)", fill = "Distance") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ylim(-15, 5)

g1

ggsave(plot = g1, 
       filename = paste0("out/sensitivity_analysis/_2_deltachange/mean_delta_change_cons_alldefs.png"))



# Thermal -----------------------------------------------------------------


for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething(area = i, what = "thermal", thresh = "cons") }
bigdf <- do.call("rbind", emplist)
row.names(bigdf) <- NULL
bigdf$archetype = "_thermal"
emplisty[[2]] <- bigdf
# Plot
bigdf_long <- bigdf %>%
  pivot_longer(
    cols = c(near_delta, far_delta),
    names_to = "distance",
    values_to = "delta_mean"
  ) %>%
  mutate(delta_sd = ifelse(distance == "near_delta", near_delta_sd, far_delta_sd))

# Plot with SD error bars
g1 <- ggplot(bigdf_long, aes(x = area, y = delta_mean, fill = distance)) +
  geom_errorbar(
    aes(ymin = delta_mean - delta_sd, ymax = -0.1),
    position = position_dodge(width = 0.9),
    width = 0.2) +
  geom_col(position = position_dodge(width = 0.9)) +
  labs(x = "Area", y = "Delta (mean ± SD)", fill = "Distance") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ylim(-20, 5)

g1
ggsave(plot = g1, 
       filename = paste0("out/sensitivity_analysis/_2_deltachange/mean_delta_change_cons_thermal.png"))



# Growth ------------------------------------------------------------------


for (i in c("channel_islands", "gaviota", "mendocino", "sonoma", "monterey")) { 
  dothething(area = i, what = "optperf", thresh = "cons") }

bigdf <- do.call("rbind", emplist)
row.names(bigdf) <- NULL
bigdf$archetype = "_optperf"
emplisty[[3]] <- bigdf
# Plot
bigdf_long <- bigdf %>%
  pivot_longer(
    cols = c(near_delta, far_delta),
    names_to = "distance",
    values_to = "delta_mean"
  ) %>%
  mutate(delta_sd = ifelse(distance == "near_delta", near_delta_sd, far_delta_sd))

# Plot with SD error bars
g1 <- ggplot(bigdf_long, aes(x = area, y = delta_mean, fill = distance)) +
  geom_errorbar(
    aes(ymin = delta_mean - delta_sd, ymax = delta_mean + delta_sd),
    position = position_dodge(width = 0.9),
    width = 0.2) +
  geom_col(position = position_dodge(width = 0.9)) +
  labs(x = "Area", y = "Delta (mean ± SD)", fill = "Distance") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ylim(-15, 35)

g1
ggsave(plot = g1, 
       filename = paste0("out/sensitivity_analysis/_2_deltachange/mean_delta_change_cons_growth.png"))




# Rbind results -----------------------------------------------------------


alldf <- do.call("rbind", emplisty)
alldf
alldf %>% write.csv("out/sensitivity_analysis/_2_deltachange/deltachangerefugia_cons.csv")
