# Merge norcal and socal 
# Jessica Bolin
# Fertilization deifnition 5


percentdays_rasts <- function(model) {
  
  model2 <- model 
  
  rr <- readRDS(paste0("out/def5/_1_percent_days/norcal_socal/", model2,
                       "_percent_days_allyrs_SoCal.RDS")) 
  tt <- readRDS(paste0("out/def5/_1_percent_days/norcal_socal/", model2,
                       "_percent_days_allyrs_NorCal.RDS"))
  mtr <- rbind(rr, tt)
  saveRDS(mtr,
          paste0("out/def5/_1_percent_days/_", model2, "_percent_days_allyrs_merged.RDS")) 
}


# Run function ------------------------------------------------------------

percentdays_rasts("ens")
percentdays_rasts("gfdltv")
percentdays_rasts("hadtv")
percentdays_rasts("ipsltv")
