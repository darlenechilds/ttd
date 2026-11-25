# ==========================================================
# Script: 05_ttd.R
#
# Project:  ttd
# Purpose: compute ttds - gammabest
# 
# Notes:  for now using LRs model based on f12 observed saturation, 
#     Improvements/updates include:
#       obtain lsw sigma2 limits for 2017-2026
#       look at sf6 obs. saturation and rerun model 
#       get MLD data, TS data, currently using digitize data from IY2024
# ==========================================================
library(oce)

source("R/ttd.r")
source("R/compute_Cxt.r")
source("R/build_lookup_table.r")
source("R/estimate_gamma.r")
source("R/f12_plot_gamma.r")
source("R/sf6_plot_gamma.r")
source("R/deep_conv_yrs.r")

# C_star - input to the system  
scenario <- "sat80"
  
if (scenario == "sat90") {
  cO<- read.csv("data/intermed/recon_surf_history_sat90.csv")
  
} else if (scenario == "sat80") {
  cO<- read.csv("data/intermed/recon_surf_history_sat80.csv")
  
} else if (scenario == "sat100") {
  cO<- read.csv("data/intermed/recon_surf_history_sat100.csv")
  
} else if (scenario == "cfc_model") {
  cO<- read.csv("data/intermed/recon_surf_history_cfc_model.csv")
  
} else if (scenario == "sf6_model") {
  cO<- read.csv("data/intermed/recon_surf_history_sf6_model.csv")
  
} else if (scenario == "sf6_model_trans") {
  cO<- read.csv("data/intermed/recon_surf_history_sf6_model_trans.csv")

} else {
  stop("Unknown saturation scenario.")
}


#approx function
cO_fun_xeff_f12 <- approxfun(cO$yr, cO$CFC12, rule = 1)  
cO_fun_xeff_sf6 <- approxfun(cO$yr, cO$SF6, rule = 1)  

# load tracer data
d_f12 <- read.csv("data/processed/ocads_clean_f12.csv")
d_f12$yr <- as.numeric(substr(d_f12$DATE,1,4))
d_sf6 <- read.csv("data/processed/ocads_clean_sf6.csv")
d_sf6$yr <- as.numeric(substr(d_sf6$DATE,1,4))

f12 <- estimate_gamma(d_f12, "CFC12")
sf6 <- estimate_gamma(d_sf6, "SF6")


par(mfrow = c(4, 1),
    mar = c(2, 4, 1, 1),
    oma = c(0, 2, 0, 0))

# par(mfrow = c(2,1), mar = c(3, 4, 2, 1) + 0.1)
f12_plot_gamma(f12)
sf6_plot_gamma(sf6)

# write.csv(f12, "data/results/f12_gamma.csv", row.names = F)
# write.csv(sf6, "data/results/sf6_gamma.csv", row.names = F)
# 
write.csv(f12, paste0("data/results/f12_gamma_", scenario, ".csv"),row.names = FALSE)
write.csv(sf6, paste0("data/results/sf6_gamma_", scenario, ".csv"),row.names = FALSE)

