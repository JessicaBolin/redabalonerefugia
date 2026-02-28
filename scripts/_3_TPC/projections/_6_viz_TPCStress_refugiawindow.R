# Visualise TPC, stress and refugia temp window
# Jessica Bolin
# May 2025
# Not needed, but interesting to view


# Dependencies ------------------------------------------------------------

library(tidyverse)
df <- readRDS("out/def3/_0_calc_stress/tpc_stress/stress_daily_ts_ens.RDS")
tempdata_and_curves <- readRDS("out/def3/_0_calc_stress/tpc_stress/TPC_curves_ens.RDS")

# Explore -----------------------------------------------------------------

df$cellID %>% unique %>% tail
tt <- subset(df, cellID == 49)
nrow(tt) #10958 values (days in 30 yr climatology)
tt <- tt[6000:10957,]
tt$stress4_abs
ggplot(tt, aes(date, stress4_abs)) +
  geom_point(aes(date, stress4_abs)) +
  geom_smooth(col = "Blue") +
  geom_hline(yintercept = quantile(tt$stress4_abs, 0.8), col = "red") +
  ggtitle("Absolute stress for site 49 
    Red line = 80th percentile of absolute values")
# Red line is the 80th percentile of absolute stress for this site
# So anything under red line is not a lot of stress (but still stress)
# Anything over red line is a lot of stress

par(mfrow=c(2,1))
site2 <- subset(tempdata_and_curves$curves, Site == 49)
plot(site2$perf, main = "TPC", ylab = "metabolic rate") 
plot(site2$stress, ylab = "Standardised stress factor", main = "Inverse TPC (Stress)")
# What is index
head(site2)
nrow(site2) #5001 

fiddy <-  quantile(tt$stress4_abs, 0.8)
stressed <- tt %>% filter(stress4_abs > fiddy)
graphics.off()
plot(stressed$date, stressed$val,
     main = "Temps corresponding above 80% stress threshold, site 49")
# Dots are days in 30 year time series corresponding to above 80% stress
head(stressed)

#So for mapping refugia, I'm interested in temperatures outside of the refugia 
# window. If a temp for a site is outside the window, that is stress. 
#subset(df, cellID==49)$val %>% range #6.303965 15.484748 #range of observed temps 




