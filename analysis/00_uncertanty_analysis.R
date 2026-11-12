# ==========================================================
# Script: 09_uncertainty_analysis.R
#
# Project:  ttd
# Purpose:  
# 
# ==========================================================

#libaries
library(oce)

#functions
source("R/get_lsw_f12sat.r")
source("R/get_lsw_sf6sat.r")
source("R/f12_solubility.r")
source("R/sf6_solubility.r")

# looking at saturation
# Start with NEADW, plot gamma for the 4 scenarios:
# 1. Fixed 90% saturation (baseline)
# 2. Fixed 80% saturation
# Time-varying CFC-12 saturation
# Time-varying tracer-specific saturation

# look at saturation in 200-2000 under differing scenarios
tv_f12 <- read.csv("data/intermed/tv_f12_saturation.csv")
tv_sf6 <- read.csv("data/intermed/tv_sf6_saturation.csv")
tv_sf6_trans <- read.csv("data/intermed/tv_sf6trans_saturation.csv")
plot(tv_f12$yr,tv_f12$f12_sat_mod, pch = 16)
points(tv_sf6$yr,tv_sf6$sf6_sat_mod, pch = 16, col = "blue")
points(tv_sf6_trans$yr,tv_sf6_trans$sf6_sat_transferred, pch = 16, col = "red")

# look at how well pred vs obs agree

# get obs data
atm_f12 <- read.csv("data/processed/noaa_f12_atm.csv")
atm_sf6 <- read.csv("data/processed/noaa_sf6_atm.csv")
f12 <- read.csv("data/processed/ocads_clean_f12.csv")
sf6 <- read.csv("data/processed/ocads_clean_sf6.csv")
sat_f12_obs <- get_lsw_f12sat(f12)  
sat_sf6_obs <- get_lsw_sf6sat(sf6)  
# merge obs and model data
d_f12 <- merge(sat_f12_obs,tv_f12, by.x = "yr")
d_sf6 <- merge(sat_sf6_obs,tv_sf6, by.x = "yr")
d_sf6 <- merge(d_sf6,tv_sf6_trans, by.x = "yr")

# plot 
plot(d_f12$f12_sat,d_f12$f12_sat_mod, 
     ylim = c(50,100),
     xlim = c(50,100),
     xlab = "Observed F12 saturation (%)",
     ylab = "Predicted F12 saturation (%)",
     pch = 16)
abline(a = 0, b = 1, lty = 2, col = "red")
plot(d_sf6$sf6_sat,d_sf6$sf6_sat_mod,
     ylim = c(50,100),
     xlim = c(50,100),
     xlab = "Observed SF6 saturation (%)",
     ylab = "Predicted SF6 saturation (%)",
     pch = 16)
abline(a = 0, b = 1, lty = 2, col = "red")
points(d_sf6$sf6_sat,d_sf6$sf6_sat_transferred, pch = 16, col = "darkblue")

# compute stats
f12_residual <- d_f12$f12_sat - d_f12$f12_sat_mod
sf6_residual <- d_sf6$sf6_sat - d_sf6$sf6_sat_mod
sf6_residual_trans <- d_sf6$sf6_sat - d_sf6$sf6_sat_transferred

# Root mean square error, bias, correlation, R2
# f12
rmse <- sqrt(mean(f12_residual^2, na.rm = TRUE))
bias <- mean(f12_residual, na.rm = TRUE)
r <- cor(d_f12$f12_sat, d_f12$f12_sat_mod, use = "complete.obs")
r2 <- r^2
# sf6
rmse <- sqrt(mean(sf6_residual^2, na.rm = TRUE))
bias <- mean(sf6_residual, na.rm = TRUE)
r <- cor(d_sf6$sf6_sat, d_sf6$sf6_sat_mod, use = "complete.obs")
r2 <- r^2
# sf6 transferred
rmse <- sqrt(mean(sf6_residual_trans^2, na.rm = TRUE))
bias <- mean(sf6_residual_trans, na.rm = TRUE)
r <- cor(d_sf6$sf6_sat, d_sf6$sf6_sat_transferred, use = "complete.obs")
r2 <- r^2

#########################################################
# compute gamma using different inputs of % saturation
# Gammas were computed using the 05_ttd.r script 
rm(list = ls())
source("R/get_water_masses.r")
files <- list.files("data/results/gamma_uncert", full.names = T)
scenario <- sub(".*gamma_", "", files)
scenario <- sub("\\.csv$", "", scenario)  
  
results <- lapply(seq_along(files), function(i) {
  d <- get_water_masses(files[i], scenario[i])
  d$tracer <- ifelse(grepl("^f12", basename(files[i])), "f12", "sf6")
  d
})
all_results <- do.call(rbind, results)

write.csv(all_results, "data/results/all_results_uncert.csv", row.names = F)

# f12 wm gamma pannel
uwm <- unique(all_results$water_mass)
wm <- "DSOW"
tr <- "sf6"
d <- subset(all_results, water_mass == wm & tracer == tr)

scenarios <- unique(d$scenario)
cols <- 1:length(scenarios)

plot(NA, xlim = range(d$yr, na.rm = TRUE),
     ylim = range(d$Gamma, na.rm = TRUE),
     xlab = "Year", ylab = expression(Gamma~"(years)"),  main = paste(wm, "-", tr))

for (i in seq_along(scenarios)) {
  
  tmp <- d[d$scenario == scenarios[i], ]
  tmp <- tmp[order(tmp$yr), ]
  lines(tmp$yr, tmp$Gamma, type = "b",  col = cols[i],  pch = i)
  }

legend("topleft", legend = scenarios, col = cols, pch = seq_along(scenarios), lty = 1)






lsw_f12 <- subset(all_results,  water_mass == 
                    "LSW intermediate" &
                    tracer == "f12" &
                    scenario %in% c("sat80", "sat90", "sat100"))
lsw_f12 <- lsw_f12[order(lsw_f12$yr, lsw_f12$scenario), ]
lsw_f12_wide <- reshape(lsw_f12, idvar = "yr",  timevar = "scenario",
  direction = "wide",  v.names = "Gamma")

lsw_f12_wide$diff_80_100 <-  lsw_f12_wide$Gamma.sat80 - lsw_f12_wide$Gamma.sat100
summary(lsw_f12_wide$diff_80_100)
lsw_f12_wide$diff_90_100 <-  lsw_f12_wide$Gamma.sat90 - lsw_f12_wide$Gamma.sat100
summary(lsw_f12_wide$diff_90_100)
lsw_f12_wide$diff_tv_100 <-  lsw_f12_wide$Gamma.cfc_model - lsw_f12_wide$Gamma.sat100
summary(lsw_f12_wide$diff_tv_100)

gamma_range <- aggregate(Gamma ~ yr,data = lsw_f12,  FUN = function(x) diff(range(x, na.rm = TRUE)))
head(gamma_range)
summary(gamma_range$Gamma)
plot(gamma_range$yr, gamma_range$Gamma,
     type = "b",
     xlab = "Year",
     ylab = "Range of Gamma (years)",
     main = "LSW Intermediate: Sensitivity to CFC-12 Saturation Scenario")
mean(gamma_range$Gamma[gamma_range$yr < 2019])
mean(gamma_range$Gamma[gamma_range$yr >= 2019])


neadw_f12 <- subset(all_results,  water_mass == 
                    "NEADW" &
                    tracer == "f12" &
                    scenario %in% c("sat80", "sat90", "sat100"))
neadw_f12 <- neadw_f12[order(neadw_f12$yr, neadw_f12$scenario), ]
neadw_f12_wide <- reshape(neadw_f12, idvar = "yr",  timevar = "scenario",
                        direction = "wide",  v.names = "Gamma")

neadw_f12_wide$diff_80_100 <-  neadw_f12_wide$Gamma.sat80 - neadw_f12_wide$Gamma.sat100
summary(neadw_f12_wide$diff_80_100)
neadw_f12_wide$diff_90_100 <-  neadw_f12_wide$Gamma.sat90 - neadw_f12_wide$Gamma.sat100
summary(neadw_f12_wide$diff_90_100)
neadw_f12_wide$diff_tv_100 <-  neadw_f12_wide$Gamma.cfc_model - neadw_f12_wide$Gamma.sat100
summary(neadw_f12_wide$diff_tv_100)

gamma_range <- aggregate(
  Gamma ~ yr,
  data = neadw_f12,
  FUN = function(x) diff(range(x, na.rm = TRUE))
)
head(gamma_range)
summary(gamma_range$Gamma)
plot(gamma_range$yr, gamma_range$Gamma,
     type = "b",
     xlab = "Year",
     ylab = "Range of Gamma (years)",
     main = "NEADW: Sensitivity to CFC-12 Saturation Scenario")
mean(gamma_range$Gamma[gamma_range$yr < 2019])
mean(gamma_range$Gamma[gamma_range$yr >= 2019])


# create a table for mean differences of gamma between scenarios 