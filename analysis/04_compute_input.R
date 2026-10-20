# ==========================================================
# Script: 04_compute_input_function.R
#
# Purpose:
#   Reconstruct surface CFC-12 and SF6 histories under
#   alternative saturation assumptions for TTD analysis.
#
# Scenarios:
#   "sat90"       - fixed 90% saturation for both tracers
#   "sat80"       - fixed 80% saturation for both tracers
#   "cfc_model"   - time-varying CFC-12 saturation for both
#   "separate"    - tracer-specific CFC-12 and SF6 saturation
# ==========================================================

source("R/f12_solubility.r")
source("R/sf6_solubility.r")

# 1. Read atmospheric histories

f12 <- read.csv("data/intermed/tv_f12_saturation.csv")
sf6 <- read.csv("data/processed/noaa_sf6_atm.csv")

# Add early years to match the CFC-12 history
sf6_pre <- data.frame(YEAR = 1949:1952, SF6 = rep(0, 4))
sf6 <- rbind(sf6_pre, sf6)

# Annual mean atmospheric SF6 mixing ratio
sf6$yr <- floor(sf6$YEAR)
sf6 <- aggregate(SF6 ~ yr, data = sf6, FUN = mean)

# Join atmospheric histories
atm <- merge(f12, sf6, by = "yr", all.x = TRUE)
d <- atm

# 2. Read historical temperature and salinity
es <- read.csv("archive/data/raw/sal_Fig8_Yashayaev2023.csv")
et <- read.csv("archive/data/raw/CT_Fig8_Yashayaev2023.csv")
es$yr <- floor(es$x)
et$yr <- floor(et$x)

ts <- merge(et, es, by = "yr")

ts <- data.frame(yr = ts$yr, CT = ts$y.x,  SA = ts$y.y)

# Match temperature and salinity to atmospheric years
d <- merge(atm, ts, by = "yr", all.x = TRUE)
d <- d[order(d$yr), ]

# Check for missing historical T/S values
if (anyNA(d$CT) || anyNA(d$SA)) {
  warning("Some years have missing temperature or salinity.")
}

# 3. Choose saturation scenario

scenario <- "cfc_model"

# Saturation values expressed as percentages
if (scenario == "sat90") {
  sat_f12 <- rep(90, nrow(d))
  sat_sf6 <- rep(90, nrow(d))
  
} else if (scenario == "sat80") {
  sat_f12 <- rep(80, nrow(d))
  sat_sf6 <- rep(80, nrow(d))
  
} else if (scenario == "cfc_model") {
  sat_f12 <- d$f12_sat_mod
  sat_sf6 <- d$f12_sat_mod
  
} else if (scenario == "separate") {
  sat_f12 <- d$f12_sat_mod
  sat_sf6 <- d$sf6_sat_mod
  
} else {
  stop("Unknown saturation scenario.")
}

# 4. Calculate effective atmospheric mixing ratios

# Atmospheric mixing ratios are in ppt
d$xeff_f12 <- d$CFC12 * sat_f12 / 100
d$xeff_sf6 <- d$SF6 * sat_sf6 / 100

# 5. Calculate solubilities

d$F_f12 <- f12_solubility(d$CT, d$SA)
d$F_sf6 <- sf6_solubility(d$CT, d$SA)

# 6. Calculate reconstructed surface concentrations

# Retain the unit conversions used in the original script
d$Cstar_f12 <- d$F_f12 * (d$xeff_f12 / 1e12) * 1e12

d$Cstar_sf6 <- d$F_sf6 * (d$xeff_sf6 / 1e12) * 1e15

# 7. Save the reconstructed surface history

out <- data.frame(yr = d$yr, CFC12 = d$Cstar_f12,  SF6 = d$Cstar_sf6)

# Check output before saving
print(head(out))
print(tail(out))
plot(out$yr,out$CFC12)
plot(out$yr,out$SF6)

# write.csv(out, paste0("data/intermed/recon_surf_history_", scenario, ".csv"),row.names = FALSE)


