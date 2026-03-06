#Table 2
# Run sensitivity analysis folder before running this

library(tidyverse)
dat <- read.csv("out/sensitivity_analysis/_2_deltachange/delta_sensitivity_meansd_inddefs.csv") 

dat2 <- dat %>% filter(area != "state") %>% filter(area !="san_diego")
dat3_mean <- dat2 %>% dplyr::select(-c(farcons_sd, nearcons_sd, farlib_sd, nearlib_sd, X))

dat3_mean %>% filter(def == "def1")    
dat3_mean %>% filter(def == "def2")    
dat3_mean %>% filter(def == "def3")    
dat3_mean %>% filter(def == "def4")    
dat3_mean %>% filter(def == "def5")    
dat3_mean %>% filter(def == "def6")    
dat3_mean %>% filter(def == "def7")    
dat3_mean %>% filter(def == "def8")    


dat3_sd <- dat2 %>% dplyr::select(-c(farcons_mean, nearcons_mean, 
                                     farlib_mean, nearlib_mean, X))
dat3_sd %>% filter(def == "def1")    
dat3_sd %>% filter(def == "def2")    
dat3_sd %>% filter(def == "def3")    
dat3_sd %>% filter(def == "def4")    
dat3_sd %>% filter(def == "def5")    
dat3_sd %>% filter(def == "def6")    
dat3_sd %>% filter(def == "def7")    
dat3_sd %>% filter(def == "def8")    
