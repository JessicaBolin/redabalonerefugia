# Ensemble persistence time series
# Jessica Bolin
# May 2025
# ETA 88 seconds (3 definition groups)

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")

# Function ----------------------------------------------------------------

persist_thresh = "lib"
area = "channel_islands"
yr_range = c(1990:2100)
what = "alldefs"

refugia_ts <- function(area, yr_range = c(1990:2100),
                       persist_thresh, what) {
  
  gfdltv <- paste0(refugia_out_wd, "/_ens/_1_mean_refugia_rasts/gfdltv/",
                  what, "_", area, "_", persist_thresh, ".nc")
  ipsltv <- paste0(refugia_out_wd, "/_ens/_1_mean_refugia_rasts/ipsltv/",
                   what, "_", area, "_", persist_thresh, ".nc")
  hadtv <- paste0(refugia_out_wd, "/_ens/_1_mean_refugia_rasts/hadtv/",
                   what, "_", area, "_", persist_thresh, ".nc")
  
  rr_gfdl <- rast(gfdltv)
  rr_ipsl <- rast(ipsltv)
  rr_had <- rast(hadtv)
  
  if (area == "state") { 
    tt_gfdl <- crop(rr_gfdl, ext(-126, -116.5, 32.5, 42))  
    tt_ipsl <- crop(rr_ipsl, ext(-126, -116.5, 32.5, 42))  
    tt_had <- crop(rr_had, ext(-126, -116.5, 32.5, 42)) } 
  
  if (area == "monterey") { 
    tt_gfdl <- crop(rr_gfdl, ext(-122.1, -121.75, 36.23, 36.65))  
    tt_ipsl <- crop(rr_ipsl, ext(-122.1, -121.75, 36.23, 36.65))  
    tt_had <- crop(rr_had, ext(-122.1, -121.75, 36.23, 36.65)) } 
  
  if (area == "sonoma") { 
    tt_gfdl <- crop(rr_gfdl, so_ext)  
    tt_ipsl <- crop(rr_ipsl, so_ext)  
    tt_had <- crop(rr_had, so_ext) } 
  
  if (area == "mendocino") { 
    tt_gfdl <- crop(rr_gfdl, fb_ext)  
    tt_ipsl <- crop(rr_ipsl, fb_ext)  
    tt_had <- crop(rr_had, fb_ext) } 
  
  if (area == "channel_islands") { 
    tt_gfdl <- crop(rr_gfdl, channel_islands)  
    tt_ipsl <- crop(rr_ipsl, channel_islands)  
    tt_had <- crop(rr_had, channel_islands) } 
  
  if (area == "gaviota") { 
    tt_gfdl <- crop(rr_gfdl, ext(-120.5, -120, 34.35, 34.53))  
    tt_ipsl <- crop(rr_ipsl, ext(-120.5, -120, 34.35, 34.53))  
    tt_had <- crop(rr_had, ext(-120.5, -120, 34.35, 34.53)) } 
  

  emplist <- list()
  
  for (i in 1:length(yr_range)) {
    
    rasty <- tt_gfdl[[i]]
    #  plot(rasty)
    total <- values(rasty, na.rm=T) %>% sum # Sum all the cells in this area
    total <- total/values(rasty, na.rm = T) %>% length
    df_gfdl <- data.frame(model = "gfdltv", val = total, year = yr_range[i])
    
    rasty <- tt_ipsl[[i]]
    total <- values(rasty, na.rm=T) %>% sum 
    total <- total/values(rasty, na.rm = T) %>% length
    df_ipsl <- data.frame(model = "ipsltv", val = total, year = yr_range[i])
    
    rasty <- tt_had[[i]]
    total <- values(rasty, na.rm=T) %>% sum 
    total <- total/values(rasty, na.rm = T) %>% length
    df_had <- data.frame(model = "hadtv", val = total, year = yr_range[i])
    
    df <- rbind(df_gfdl, df_ipsl, df_had)
    ensdf <- data.frame(model = "ens", 
                        year = yr_range[i], 
                        val = (df_gfdl$val + df_had$val +df_ipsl$val)/3)
    df <- rbind(df, ensdf)
    emplist[[i]] <- df
    
  }
  
  all1 <- do.call("rbind", emplist)
 all1$val <- all1$val * 100
  
  g1 <- ggplot(data = all1, aes(x = year)) +
    annotate("rect", xmin = 1990, xmax = 2010, ymin = -0, ymax = 100,
             fill = "grey", alpha = 0.6) +
    annotate("rect", xmin = 2020, xmax = 2050, ymin = -0, ymax = 100,
             fill = "grey", alpha = 0.6) +
    annotate("rect", xmin = 2070, xmax = 2100, ymin = -0, ymax = 100,
             fill = "grey", alpha = 0.6) +
    geom_line(data = all1 %>% filter(model == "gfdltv"), 
              aes(y = val, color = "gfdltv"), size = 0.4) +
    geom_line(data = all1 %>% filter(model == "hadtv"), 
              aes(y = val, color = "hadtv"), size = 0.4)  +
    geom_line(data = all1 %>% filter(model == "ipsltv"), 
              aes(y = val, color = "ipsltv"), size = 0.4)  +
    geom_line(data = all1 %>% filter(model == "ens"), 
              aes(y = val, color = "ens"), size = 2) + 
    scale_color_manual(values = c("ens" = "black",
                                  "gfdltv" = "#8E4A49",
                                  "ipsltv" = "#BDC4A7",
                                  "hadtv" = "#3F7CAC"),
                       name = "Model") +
    labs(title = paste0(what, " | ", area, " | ", persist_thresh, " refugia conditions met"),
         x = "Year", y = "Percent of year (%)") +
    theme_minimal() +
    ylim(0, 100) +
    theme(panel.grid.minor = element_blank(),
          plot.margin = unit(c(1, 0.1, .1, 0.1), "cm"),
          axis.title = element_text(size = 20, family = "Arial Narrow", face = "bold"),
          axis.text = element_text(size = 20, family = "Arial Narrow"),
          axis.title.x = element_text(margin = margin(t = 10, r = -20)),
          legend.title = element_text(size = 20, family = "Arial Narrow"),
          legend.text = element_text(size = 16, family = "Arial Narrow"),
          title = element_text(size = 16, family = "Arial Narrow")) +
    geom_hline(aes(yintercept = 50), lty = "dashed") +
    geom_hline(aes(yintercept = 95), lty = "dashed")
    
#  g1
  ggsave(g1, 
         filename = paste0(refugia_out_wd, "/_ens/_7_refugia_ts/", what, "/",
                           "_", area, "_", persist_thresh, 
                           ".png"),
         width = 8, height = 4)
  
}


# Run function ------------------------------------------------------------



tic(); for (k in c("monterey", "channel_islands", "sonoma", "mendocino",
                   "gaviota")) {
  for (m in c("alldefs", "optperf", "thermal")) {
    for (t in c("lib", "cons")) {
        refugia_ts(area = k, 
                   persist_thresh = t, 
                   what = m,
                   yr_range = c(1990:2100))
    } 
      }
    }; toc() #139 seconds

