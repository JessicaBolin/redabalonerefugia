# Time series of refugia for Def 1
# % of refugia in the area per year 
# Author: Jessica Bolin
# Outputs: .png images of time series in scripts/refugia_defs/out/def1/_6_refugia_ts_figs
# Threshold = cumulative ˚C for the year above the stress definition


# Dependencies ------------------------------------------------------------

source("scripts/_helpers.R")
indir = "out/def1/_2_totalstress/"

# Function - refugia ------------------------------------------------------------
# 
yr_range = c(1990:2100)
area = "gaviota"
i = 1
thresh = "lib"

readme <- function(area, yr_range = c(1990:2100), thresh) {
  
  q1files <- list.files("out/def1/_4_refugia_rasts_mp", 
                        full.names = T,
                        pattern = paste0(thresh))
  
  hhh <- q1files[grep("gfdl", q1files)]
  rr_gfdl <- rast(hhh[grep(area, hhh)])
  
  hhh <- q1files[grep("ipsltv", q1files)]
  rr_ipsl <- rast(hhh[grep(area, hhh)])
  
  hhh <- q1files[grep("hadtv", q1files)]
  rr_had <- rast(hhh[grep(area, hhh)])
  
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
    
    rasty <- tt_gfdl[[i]] #stress rast
    #plot(rasty) 
    total <- values(rasty, na.rm=T) %>% sum #119 refugia
    totalnon <- which(values(rasty, na.rm=T) == 0) %>% length # 110 non refugia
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
  #head(all1)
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
    labs(title = paste0(area, " | % case study area as refugia | ", "threshold: ", thresh, "˚C"),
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
  
  g1
  ggsave(g1, 
         filename = paste0("out/def1/_6b_refugia_ts_figs_mp/",
                           "_refugia_", area, "_", thresh, "_ts.png"),
         width = 8, height = 4)
  
}


# Run function ------------------------------------------------------------

tic(); for (k in c("monterey", "channel_islands", "sonoma", "mendocino", "gaviota")) {
  for (h in c("lib", "cons")) {
    readme(area = k, thresh = h)
  }
}; toc() #49 seconds
