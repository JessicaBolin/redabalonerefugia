# Prep for TPC Curve
# Last script calculated the optimum temp (climatology) at each grid cell across
# 1995-2024. Now, we convert temps to kelvin, apply a scaling factor and inactivation
# parameter to each site temp 
# (that adjusts how strongly stress increases as site temp approaches thermal limit). 

# AUthor: Jessica Bolin
# Updated: October 2025


# Dependencies ------------------------------------------------------------

library(tidyverse)

# Function ----------------------------------------------------------------

model = "hadtv"

prep_TPC <- function(model) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  Topt_sites <- readRDS(paste0(
    "out/def3/_0_calc_stress/climatology/Topt_", model2, "_0-1571.RDS"))
  #nrow(Topt_sites)
  tempdata2 <- readRDS(paste0(
    "out/def3/_0_calc_stress/climatology/climatologyprepdf_", model2, "1990-2019.RDS"))
  
  # Sequence of values for TPC
  TT = seq(from = 0, to = 50, by = .01)
  TK = TT + 273.15  # Convert to Kelvin
  Topt_sites$ToptK <- Topt_sites$Topt + 273.15
  
  # Define MTE parameters
  alpha = 0.75
  E_r = 0.65
  E_i = 2.035
  k = 8.62e-5
  Tmax = 27.5 #From Diaz et al 2000 J Therm Bio (CTMax50%)
  
  # Scaling factor that adjusts how strongly stress increases as site temp approaches thermal limit
  Topt_sites$scf1 <- 10^ (-.03 * (Tmax-Topt_sites$Topt) + .28)
  # plot(Topt_sites$Topt, Topt_sites$scf1, xlab = "Climatology", ylab = "Scaling factor",
  #      main = "Scaling factor that adjusts how strongly stress 
  #      increases as site temp approaches thermal limit")
  
  # Inactivation parameter which characterzes decline in metabolic rate above optimal temp
  Topt_sites$E_if1 <- E_i * exp(Topt_sites$scf1)
  #Topt_sites %>% head(3)
  
  # plot(Topt_sites$Topt, Topt_sites$E_if1, 
  #      xlab = "Climatology", 
  #      ylab = "site-specific adjusted inactivation parameter",
  #      main = "Site-specific adjusted inactivation parameter: 
  #      Higher temps above Topt = more metabolic stress")
  
  # What is this? 
  M = 1
  
  #4. TPC def
  #Create TPC for each site
  #tempdata2 %>% nrow # 24,729,432
  site_vector <- as.character(unique(tempdata2$cellID)) 
  curves <- as.list(rep(NA, length = length(site_vector)))
  names(curves) <- site_vector
 # s = 1
  for(s in 1:length(curves)) { #for each site...
    
    #Subset site data
    siteofinterest <- Topt_sites[Topt_sites$Site==site_vector[s],]
    
    # P01 = determines how metabolic performance changes with temperature.
    P01 <- exp(-E_r/(k * TK)) * 
      (1 +(E_r/(siteofinterest$E_if1-E_r) *
             exp(siteofinterest$E_if1 * 
                   (1/(k * (siteofinterest$ToptK))-1/(k *TK)))))^-1
    
    # P1 = Calculate stress associated with the curve 
    P1 <- P01 * M^alpha 
    P1 <- 1 - P1/max(P1) # normalizes the values between 0 and 1, representing the relative stress level at different temperatures.
    
    # Input data into list
    curves[[s]] <- data.frame(Site = rep(site_vector[s], length(P01)),
                              perf = P01,
                              stress = P1)
   # print(s)
  }
  
  rm(P01,P1,s)
  curves <- bind_rows(curves)
  tempdata_and_curves = list(tempdata2, curves)
  names(tempdata_and_curves) <- c("tempdata_stress4","curves")

  saveRDS(tempdata_and_curves, 
          paste0("out/def3/_0_calc_stress/tpc_stress/TPC_curves_", model2, ".RDS"))

}


# Run function ------------------------------------------------------------

#prep_TPC("gfdltv")
#prep_TPC("hadtv")
#prep_TPC("ipsltv")
prep_TPC("ens") 

# Visualize ---------------------------------------------------------------


curves <- readRDS(paste0("out/def3/_0_calc_stress/tpc_stress/TPC_curves_",
                 "hadtv", ".RDS"))$curves
curves$Site %>% unique
testy <- subset(curves, Site == 36995)
par(mfrow=c(2,1)); plot(testy$perf); plot(testy$stress)
testy <- subset(curves, Site == 8061)
par(mfrow=c(2,1)); plot(testy$perf); plot(testy$stress)


