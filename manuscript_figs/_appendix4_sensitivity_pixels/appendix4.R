# Appendix 4 - table of persistence values and no. of pixels for each
# area-threshold-timeperiod-archetype combination

# Run scripts/_7_sensitivity_analysis_delta/_1_tableofpixels_nerea.R before
# running this

# Ensembled (all defs)
dat <- read.csv("out/sensitivity_analysis/_1_pixels/alldefs.csv")
dat
dat %>% filter(area == "monterey") 

# Growth 
dat2 <- read.csv("out/sensitivity_analysis/_1_pixels/optperf.csv")
dat2 %>% filter(area == "sonoma") 

# Thermal
dat3 <- read.csv("out/sensitivity_analysis/_1_pixels/thermal.csv")
dat3 %>% filter(area == "monterey") 
