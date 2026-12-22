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

# 1. Read data

# % saturation
f12_tv_sat <- read.csv("data/intermed/tv_f12_saturation.csv")
sf6_tv_sat <- read.csv("data/intermed/tv_sf6_saturation.csv")
sf6trans_tv_sat <- read.csv("data/intermed/tv_sf6trans_saturation.csv")

# choose Saturation input
sat <- f12_tv_sat

# historical atm 
sf6_atm <- read.csv("data/processed/noaa_sf6_atm.csv")
pre <- data.frame(YEAR = 1949:1952, SF6 = rep(0, 4))
pre$YEAR <- pre$YEAR+0.5
sf6_atm <- rbind(pre, sf6_atm)
sf6_atm$yr <- floor(sf6_atm$YEAR)

f12_atm <- read.csv("data/processed/noaa_f12_atm.csv")
f12_atm$yr <- floor(f12_atm$YEAR)

# Annual mean atmospheric SF6 mixing ratio
atm <- merge(f12_atm,sf6_atm, by = "yr")

atm_cfc12 <- aggregate(CFC12 ~ yr, data = atm, FUN = mean)
atm_sf6 <- aggregate(SF6 ~ yr, data = atm, FUN = mean)

# Join atmospheric histories
d <- merge(sat, atm_cfc12, by = "yr", all.x = TRUE)
d <- merge(d, atm_sf6, by = "yr", all.x = TRUE)


# 2. Read historical temperature and salinity
es <- read.csv("archive/data/raw/sal_Fig8_Yashayaev2023.csv")
et <- read.csv("archive/data/raw/CT_Fig8_Yashayaev2023.csv")
es$yr <- floor(es$x)
et$yr <- floor(et$x)

ts <- merge(et, es, by = "yr")
ts <- data.frame(yr = ts$yr, CT = ts$y.x,  SA = ts$y.y)

# Match temperature and salinity to atmospheric years
d <- merge(d, ts, by = "yr", all.x = TRUE)
d <- d[order(d$yr), ]

# Check for missing historical T/S values
if (anyNA(d$CT) || anyNA(d$SA)) {
  warning("Some years have missing temperature or salinity.")
}

# 3. Choose saturation scenario

scenario <- "sat80"

# Saturation values expressed as percentages
if (scenario == "sat90") {
  sat_f12 <- rep(90, nrow(d))
  sat_sf6 <- rep(90, nrow(d))
  
} else if (scenario == "sat80") {
  sat_f12 <- rep(80, nrow(d))
  sat_sf6 <- rep(80, nrow(d))

  } else if (scenario == "sat100") {
  sat_f12 <- rep(100, nrow(d))
  sat_sf6 <- rep(100, nrow(d))
  
} else if (scenario == "cfc_model") {
  sat_f12 <- d$f12_sat_mod
  # sat_sf6 <- d$f12_sat_mod
  
} else if (scenario == "sf6_model") {
  # sat_f12 <- d$f12_sat_mod
  sat_sf6 <- d$sf6_sat_mod

} else if (scenario == "sf6_model_trans") {
  # sat_f12 <- d$f12_sat_mod
  sat_sf6 <- d$sf6_sat_transferred
  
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

# 7. Save the reconstructed surface history for fixed saturations
# out <- data.frame(yr = d$yr, CFC12 = d$Cstar_f12, SF6 = d$Cstar_sf6)

#cfc12
out <- data.frame(yr = d$yr, CFC12 = d$Cstar_f12)
#sf6 
# out <- data.frame(yr = d$yr,  SF6 = d$Cstar_sf6)


# Check output before saving
print(head(out))
print(tail(out))
plot(out$yr,out$CFC12)
plot(out$yr,out$SF6)

write.csv(out, paste0("data/intermed/recon_surf_history_", scenario, ".csv"),row.names = FALSE)


