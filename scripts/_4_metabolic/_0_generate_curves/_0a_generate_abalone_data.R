# SCRIPT from DUncan et al 2023 Nat Comm.
# Modified by Jessica Bolin
# Read in abalone data 
# Full script is `analysis_script.R`
# DON'T NEED TO RUN THIS - doesn't produce anything

source("scripts/_helpers.R")

library(tidyverse)
library(respirometry)
library(viridis)
library(ggpubr)
library(gridExtra)
library(robis)
library(raster)
library(oce)
library(rgbif)
library(marmap)
library(reshape)

# Dependencies ------------------------------------------------------------

data <- read.csv("scripts/_4_metabolic/_0_generate_curves/data.csv", header = TRUE)
data$pcrit_kpa <- conv_o2(data$pcrit, 
                          from = "percent_a.s.", 
                          to = "kPa", 
                          temp = data$temp, 
                          sal = 35,
                          atm_pres = 1013.25) # convert oxy units to kpa
kelvin <- 273.15 # kelvin constant
kb <- 8.6173324e-5 # Boltzmann constant
data$inv_temp_arr <- 1/((data$temp + kelvin) * kb) # arrenhius temp column
abalone_data <- subset(data, species == "red abalone")

normalize <- function(x) {
  return ((x - min(x)) / (max(x) - min(x)))
}



##-------##
##  SMR  ##
##-------##

smr_arr_mod_abalone <- lm(log(smr) ~ inv_temp_arr, data = abalone_data) # model temp relationship
abalone_data$temp_norm_smr <- abalone_data$smr*(exp((smr_arr_mod_abalone$coefficients[2]*-1)/((abalone_data$temp + kelvin)*kb))) #temp normalize smr data
mass_scaler_mod_abalone <- lm(log(temp_norm_smr) ~ log(wet_mass), data = abalone_data) # model temp normalized smr vs mass relationship
mass_scaler_abalone <- as.numeric(mass_scaler_mod_abalone$coefficients[2]) # get smr mass scaling relationship for abalone
abalone_data$mass_norm_smr <- abalone_data$smr/(abalone_data$wet_mass^mass_scaler_abalone)
smr_arr_mod_final_abalone <- lm(log(mass_norm_smr) ~ inv_temp_arr, data = abalone_data) # model arrhenius temperature relationship
smr_slope_abalone <- as.numeric(smr_arr_mod_final_abalone$coefficients[2]) # get arrhenius model parameters
smr_intercept_abalone <- exp(as.numeric(smr_arr_mod_final_abalone$coefficients[1]))
smr_abalone_predict_df <- data.frame(temp = seq(0,35,1)) # get smr predictions for different masses with calibrated eqn
smr_abalone_predict_df$smr_10g <- smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(smr_abalone_predict_df$temp+kelvin))))*(25^mass_scaler_abalone)
smr_abalone_predict_df$smr_150g <- smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(smr_abalone_predict_df$temp+kelvin))))*(50^mass_scaler_abalone)

##---------##
##  pcrit  ##
##---------##

pcrit_arr_mod_abalone <- lm(log(pcrit_kpa) ~ inv_temp_arr, data = subset(abalone_data, temp > 7))
pcrit_arr_mod_abalone$coefficients[2] # check slope
abalone_data$temp_norm_pcrit <- abalone_data$pcrit_kpa*(exp((pcrit_arr_mod_abalone$coefficients[2]*-1)/((abalone_data$temp + kelvin)*kb))) #temp normalise pcrit data
mass_scaler_pcrit_mod_abalone <- lm(log(temp_norm_pcrit) ~ log(wet_mass), data = subset(abalone_data, temp > 7)) # model temp normalized pcrit vs mass relationship
mass_scaler_pcrit_abalone <- as.numeric(mass_scaler_pcrit_mod_abalone$coefficients[2]) # get pcrit mass scaling relationship for abalone
abalone_data$mass_norm_pcrit <- abalone_data$pcrit_kpa/(abalone_data$wet_mass^mass_scaler_pcrit_abalone) # get mass normalised pcrit
pcrit_mod_abalone <- lm(log(mass_norm_pcrit) ~ temp, data = abalone_data) # model pcrit data with an exponential in lieu of MI 2.0
m <- exp(pcrit_mod_abalone$coefficients[1])
n <- pcrit_mod_abalone$coefficients[2]
pcrit_abalone_predict_df <- data.frame(temp = seq(0,35,1)) # create prediction dataframe
pcrit_abalone_predict_df$pcrit_25g <- (m*(exp(pcrit_abalone_predict_df$temp*n)))*(25^mass_scaler_pcrit_abalone) # predict for different sized organism
pcrit_abalone_predict_df$pcrit_50g <- (m*(exp(pcrit_abalone_predict_df$temp*n)))*(50^mass_scaler_pcrit_abalone)

##-------##
##  AMI  ##
##-------##

## create data frame for plots
oxygen <- rep(1:23,each = 41)
temp <- rep(seq(0,40,1),23)
ami_df_abalone <- data.frame(oxygen, temp)
mass_abalone <- 37.5 # mid point of urchins tested
ami_df_abalone$ami <- (ami_df_abalone$oxygen*(((smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(ami_df_abalone$temp+kelvin))))*(mass_abalone^mass_scaler_abalone)))/
                                                ((m*(exp(ami_df_abalone$temp*n)))*(mass_abalone^mass_scaler_pcrit_abalone)))) - 
  (smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(ami_df_abalone$temp+kelvin))))*(mass_abalone^mass_scaler_abalone))
ami_df_abalone$ami <- ifelse(ami_df_abalone$ami <= 0, NA, ami_df_abalone$ami)


##-----------------------------------------------------
## effect of oxygen availability on optimum temperature
##-----------------------------------------------------

oxy_100_abalone <- data.frame(temp = seq(0,35,1), kpa = rep(21,36))
oxy_50_abalone <- data.frame(temp = seq(0,35,1), kpa = rep(10.5,36))

oxy_100_abalone$ami <- (oxy_100_abalone$kpa*(((smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(oxy_100_abalone$temp+kelvin))))*(mass_abalone^mass_scaler_abalone)))/
                                               ((m*(exp(oxy_100_abalone$temp*n)))*(mass_abalone^mass_scaler_pcrit_abalone)))) - 
  (smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(oxy_100_abalone$temp+kelvin))))*(mass_abalone^mass_scaler_abalone))

oxy_50_abalone$ami <- (oxy_50_abalone$kpa*(((smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(oxy_50_abalone$temp+kelvin))))*(mass_abalone^mass_scaler_abalone)))/
                                             ((m*(exp(oxy_50_abalone$temp*n)))*(mass_abalone^mass_scaler_pcrit_abalone)))) - 
  (smr_intercept_abalone*(exp(smr_slope_abalone/(kb*(oxy_50_abalone$temp+kelvin))))*(mass_abalone^mass_scaler_abalone))

oxy_100_abalone$ami <- ifelse(oxy_100_abalone$ami < 0, 0, oxy_100_abalone$ami)
oxy_50_abalone$ami <- ifelse(oxy_50_abalone$ami < 0, 0, oxy_50_abalone$ami)

oxy_100_abalone$ami_norm <- normalize(oxy_100_abalone[,3])
oxy_50_abalone$ami_norm <- normalize(oxy_50_abalone[,3])

head(oxy_100_abalone)
head(oxy_50_abalone)

abalone_topt_oxy <- ggplot()+
  geom_line(data = subset(oxy_50_abalone, ami_norm > 0), aes(x = temp, y = ami_norm, colour = "b"), size = 2)+
  geom_line(data = subset(oxy_100_abalone, ami_norm > 0), aes(x = temp, y = ami_norm, colour = "a"), size = 2)+
  scale_colour_manual(values = c('firebrick','tomato'),
                      labels = c('21 kPa', '10.5 kPa'),
                      name = 'Oxygen') +
  geom_segment(aes(x = 18, y = 0, xend = 18, yend = 1), colour = "firebrick", linetype = 'dashed', size = 1)+
  geom_segment(aes(x = 9, y = 0, xend = 9, yend = 1), colour = "tomato", linetype = 'dashed', size = 1)+
  scale_x_continuous(breaks = seq(0,35,5), limits = c(0,35), expand = c(0.01,0.01)) +
  scale_y_continuous(breaks = seq(0,1.1,0.2), limits = c(0,1.1), expand = c(0.01,0.01)) +
  labs(x=expression(paste("Temperature (" ^{o},"C)")))+
  labs(y=expression(paste("normalized AMI (", ~phi[A]^{"'"}, ")")))+
  theme_bw() +
  theme(panel.border = element_rect(colour="black", fill=NA, size=0.4), 
        axis.line=element_line(colour="black", size=0.3))+
  theme(legend.position = c (0.875,0.85),
        legend.background = element_rect(colour = NA, fill = "transparent"))+
  annotate(geom="text", x=1.5, y=1.05, label="(b)", fontface = "bold")+
  theme(text = element_text(size=11))+
  annotate('text', x = 22, y = 0.7, label = '18 °C', size = 4)+
  annotate('text', x = 12, y = 0.7, label = '9 °C', size = 4)

abalone_topt_oxy

# Interpolate the curves for a range of oxygens ---------------------------

oxy_100_abalone
oxy_50_abalone
