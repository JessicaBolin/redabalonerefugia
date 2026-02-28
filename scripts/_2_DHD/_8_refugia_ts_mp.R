# Time series of refugia for Def 2
# % of refugia in the area per year 
# Author: Jessica Bolin
# Created: January 2025, april 2025
# Outputs: .png images of time series in out/def2/_5_refugia_ts_figs_mp
# ETA: 30 sec

# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")


# Function - refugia ------------------------------------------------------------

yr_range = c(1990:2100)
area = "monterey"
i = 1
thresh = "lib"

readme <- function(area, yr_range = c(1990:2100), thresh) {
  
  gfdltv <- list.files("out/def2/_3_refugia_rasts_mp/", full.names = T, pattern = "gfdltv")  
  gfdltv <- gfdltv[grep(thresh, gfdltv)]
  gfdltv <- gfdltv[grep(area, gfdltv)]
  
  hadtv <- list.files("out/def2/_3_refugia_rasts_mp/", full.names = T, pattern = "hadtv")  
  hadtv <- hadtv[grep(thresh, hadtv)]
  hadtv <- hadtv[grep(area, hadtv)]
  
  ipsltv <- list.files("out/def2/_3_refugia_rasts_mp/", full.names = T, pattern = "ipsltv")  
  ipsltv <- ipsltv[grep(thresh, ipsltv)]
  ipsltv <- ipsltv[grep(area, ipsltv)]
  
  rr_gfdl <- rast(gfdltv)
  rr_ipsl <- rast(ipsltv)
  rr_had <- rast(hadtv)
  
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
    #i = 1
    rasty <- tt_gfdl[[i]] #stress rast
    #plot(rasty) 
    total <- values(rasty, na.rm=T) %>% sum # n cells refugia
    totalnon <- which(values(rasty, na.rm=T) == 0) %>% length #  non refugia
    ratiorefugia <- total/(total+totalnon)
    df_gfdl <- data.frame(model = "gfdltv", val = ratiorefugia, year = yr_range[i])
    
    rasty <- tt_ipsl[[i]]
    total <- values(rasty, na.rm=T) %>% sum #119 refugia
    totalnon <- which(values(rasty, na.rm=T) == 0) %>% length # 110 non refugia
    ratiorefugia <- total/(total+totalnon)
    df_ipsl <- data.frame(model = "ipsltv", val = ratiorefugia, year = yr_range[i])
    
    rasty <- tt_had[[i]]
    total <- values(rasty, na.rm=T) %>% sum #119 refugia
    totalnon <- which(values(rasty, na.rm=T) == 0) %>% length # 110 non refugia
    ratiorefugia <- total/(total+totalnon)
    df_had <- data.frame(model = "hadtv", val = ratiorefugia, year = yr_range[i])
    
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
    labs(title = paste0(area, " | % case study area as refugia | ", thresh, "˚C" ),
         x = "Year",
         y = "%") +
    ylim(0, 100) +
    theme_minimal() +
    theme(panel.grid.minor = element_blank(),
          plot.margin = unit(c(1, 0.1, .1, 0.1), "cm"),
          axis.title = element_text(size = 20, family = "Arial Narrow", face = "bold"),
          axis.text = element_text(size = 20, family = "Arial Narrow"),
          axis.title.x = element_text(margin = margin(t = 10, r = -20)),
          legend.title = element_text(size = 20, family = "Arial Narrow"),
          legend.text = element_text(size = 16, family = "Arial Narrow"),
          title = element_text(size = 16, family = "Arial Narrow")) 
  
  #g1
  ggsave(g1, 
         filename = paste0("out/def2/_5_refugia_ts_figs_mp/",
                "_refugia_", area, "_", thresh, "thresh_ts.png"),
         width = 8, height = 4)
  
}


# Run function ------------------------------------------------------------

tic(); for (k in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (l in c("lib", "cons")) {
  readme(area = k, thresh = l)
}
  }; toc() ##23 seconds



