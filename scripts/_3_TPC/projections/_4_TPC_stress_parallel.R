# Jessica Bolin
# April 2025
# Use the TPC to create a daily time series of ‘stress’ for each site, based on
# observed temperature and metabolic performance!.
# ETA 40 min

# Function ----------------------------------------------------------------

refugia_TPC_parallel <- function(model) {
  
  if (model == "^zoom") { model2 <- "zoom" } else { model2 <- model }
  
  # Load data
  Topt_sites <- readRDS(paste0(
    "out/def3/_0_calc_stress/climatology/Topt_", model2, "_0-1571.RDS"))
  
  tempdata2 <- readRDS(paste0(
    "out/def3/_0_calc_stress/climatology/climatologyprepdf_", 
    model2, "1990-2019.RDS"))
  
  # Constants
  TT <- seq(0, 50, 0.01)
  TK <- TT + 273.15
  alpha <- 0.75
  E_r <- 0.65
  E_i <- 2.035
  k <- 8.62e-5
  Tmax <- 27.5
  M <- 1
  
  Topt_sites$ToptK <- Topt_sites$Topt + 273.15
  Topt_sites$scf1 <- 10^(-0.03 * (Tmax - Topt_sites$Topt) + 0.28)
  Topt_sites$E_if1 <- E_i * exp(Topt_sites$scf1)
  
  site_vector <- as.character(unique(tempdata2$cellID))
  
  # Function to process one site
  process_site <- function(site_id) {
    df <- tempdata2[tempdata2$cellID == site_id, ]
    sitey <- Topt_sites[Topt_sites$Site == site_id, ]
    
    cels <- df$val + 273.15
    
    # Performance function
    P0 <- exp(-E_r / (k * cels)) * 
      (1 + (E_r / (sitey$E_if1 - E_r) * 
              exp(sitey$E_if1 * 
                    (1 / (k * sitey$ToptK) - 1 / (k * cels)))))^-1
    
    daily_stress <- 1 - P0 / max(P0)
    
    df$stress4_dev <- abs(daily_stress * (df$val - sitey$Topt))
    df$stress4_abs <- abs(daily_stress * df$val)
    
    return(df)
  }
  
  # Run in parallel
  num_cores <- 15
  emplist <- mclapply(site_vector, process_site, mc.cores = num_cores)
  
  # Combine and save
  final_df <- bind_rows(emplist)
  
  saveRDS(final_df, paste0(
    "out/def3/_0_calc_stress/refugia/stress_refugia_ts_", model2, ".RDS"))
}


# Run function ------------------------------------------------------------

tic();refugia_TPC_parallel("hadtv"); toc() #10 minutes
refugia_TPC_parallel("gfdltv")
refugia_TPC_parallel("ipsltv")
refugia_TPC_parallel("ens")


# Test --------------------------------------------------------------------

rr <- readRDS(paste0("out/def3/_0_calc_stress/refugia/stress_refugia_ts_ens.RDS"))
head(rr);nrow(rr) #17215018
rr <- readRDS(paste0("out/def3/_0_calc_stress/refugia/stress_refugia_ts_hadtv.RDS"))
head(rr);nrow(rr) #17215018
