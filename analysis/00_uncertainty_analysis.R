# ==========================================================
# Script: 09_uncertainty_analysis.R
#
# Project:  ttd
# Purpose:  
# 
# ==========================================================

# #libaries
# library(oce)
# 
# #functions
# source("R/get_lsw_f12sat.r")
# source("R/get_lsw_sf6sat.r")
# source("R/f12_solubility.r")
# source("R/sf6_solubility.r")
# 
# # looking at saturation
# # Start with NEADW, plot gamma for the 4 scenarios:
# # 1. Fixed 90% saturation (baseline)
# # 2. Fixed 80% saturation
# # Time-varying CFC-12 saturation
# # Time-varying tracer-specific saturation
# 
# # look at saturation in 200-2000 under differing scenarios
# tv_f12 <- read.csv("data/intermed/tv_f12_saturation.csv")
# tv_sf6 <- read.csv("data/intermed/tv_sf6_saturation.csv")
# tv_sf6_trans <- read.csv("data/intermed/tv_sf6trans_saturation.csv")
# plot(tv_f12$yr,tv_f12$f12_sat_mod, pch = 16)
# points(tv_sf6$yr,tv_sf6$sf6_sat_mod, pch = 16, col = "blue")
# points(tv_sf6_trans$yr,tv_sf6_trans$sf6_sat_transferred, pch = 16, col = "red")
# 
# # look at how well pred vs obs agree
# 
# # get obs data
# atm_f12 <- read.csv("data/processed/noaa_f12_atm.csv")
# atm_sf6 <- read.csv("data/processed/noaa_sf6_atm.csv")
# f12 <- read.csv("data/processed/ocads_clean_f12.csv")
# sf6 <- read.csv("data/processed/ocads_clean_sf6.csv")
# sat_f12_obs <- get_lsw_f12sat(f12)  
# sat_sf6_obs <- get_lsw_sf6sat(sf6)  
# # merge obs and model data
# d_f12 <- merge(sat_f12_obs,tv_f12, by.x = "yr")
# d_sf6 <- merge(sat_sf6_obs,tv_sf6, by.x = "yr")
# d_sf6 <- merge(d_sf6,tv_sf6_trans, by.x = "yr")
# 
# # plot 
# plot(d_f12$f12_sat,d_f12$f12_sat_mod, 
#      ylim = c(50,100),
#      xlim = c(50,100),
#      xlab = "Observed F12 saturation (%)",
#      ylab = "Predicted F12 saturation (%)",
#      pch = 16)
# abline(a = 0, b = 1, lty = 2, col = "red")
# plot(d_sf6$sf6_sat,d_sf6$sf6_sat_mod,
#      ylim = c(50,100),
#      xlim = c(50,100),
#      xlab = "Observed SF6 saturation (%)",
#      ylab = "Predicted SF6 saturation (%)",
#      pch = 16)
# abline(a = 0, b = 1, lty = 2, col = "red")
# points(d_sf6$sf6_sat,d_sf6$sf6_sat_transferred, pch = 16, col = "darkblue")
# 
# # compute stats
# f12_residual <- d_f12$f12_sat - d_f12$f12_sat_mod
# sf6_residual <- d_sf6$sf6_sat - d_sf6$sf6_sat_mod
# sf6_residual_trans <- d_sf6$sf6_sat - d_sf6$sf6_sat_transferred
# 
# # Root mean square error, bias, correlation, R2
# # f12
# rmse <- sqrt(mean(f12_residual^2, na.rm = TRUE))
# bias <- mean(f12_residual, na.rm = TRUE)
# r <- cor(d_f12$f12_sat, d_f12$f12_sat_mod, use = "complete.obs")
# r2 <- r^2
# # sf6
# rmse <- sqrt(mean(sf6_residual^2, na.rm = TRUE))
# bias <- mean(sf6_residual, na.rm = TRUE)
# r <- cor(d_sf6$sf6_sat, d_sf6$sf6_sat_mod, use = "complete.obs")
# r2 <- r^2
# # sf6 transferred
# rmse <- sqrt(mean(sf6_residual_trans^2, na.rm = TRUE))
# bias <- mean(sf6_residual_trans, na.rm = TRUE)
# r <- cor(d_sf6$sf6_sat, d_sf6$sf6_sat_transferred, use = "complete.obs")
# r2 <- r^2
# 
# #########################################################
# # compute gamma using different inputs of % saturation
# # Gammas were computed using the 05_ttd.r script 
# rm(list = ls())
# source("R/get_water_masses.r")
# files <- list.files("data/results/gamma_uncert", full.names = T)
# scenario <- sub(".*gamma_", "", files)
# scenario <- sub("\\.csv$", "", scenario)  
#   
# results <- lapply(seq_along(files), function(i) {
#   d <- get_water_masses(files[i], scenario[i])
#   d$tracer <- ifelse(grepl("^f12", basename(files[i])), "f12", "sf6")
#   d
# })
# all_results <- do.call(rbind, results)
# 
# write.csv(all_results, "data/results/all_results_uncert.csv", row.names = F)

###########################
# create a table for mean differences of gamma between scenarios 
d_all <- read.csv("data/results/all_results_uncert.csv")

# subset years for f12 comparison 
d_f12 <- subset(d_all, tracer == "f12", select = c(yr, water_mass, scenario, Gamma))
d_f12_wide <- reshape(d_f12, idvar = c("yr", "water_mass"), timevar = "scenario", direction = "wide")
# cal differences
d_f12_wide$diff_80_90 <-
  abs(d_f12_wide$Gamma.sat80 - d_f12_wide$Gamma.sat90)
d_f12_wide$diff_80_100 <-
  abs(d_f12_wide$Gamma.sat80 - d_f12_wide$Gamma.sat100)
d_f12_wide$diff_80_tv <-
  abs(d_f12_wide$Gamma.sat80 - d_f12_wide$Gamma.cfc_model)

#assign year period
d_f12_wide$period <- NA
d_f12_wide$period[d_f12_wide$yr <= 2006] <- "Early"
d_f12_wide$period[d_f12_wide$yr >= 2007 & d_f12_wide$yr <= 2018] <- "Middle"
d_f12_wide$period[d_f12_wide$yr >= 2019] <- "Recent"

d_f12_summary <- aggregate(cbind(diff_80_90, diff_80_100, diff_80_tv) ~
    water_mass + period, data = d_f12_wide, FUN = mean)

d_f12_summary$n <- aggregate(yr ~ water_mass + period,data = d_f12_wide,FUN = length)$yr

d_f12_summary[, 3:5] <- round(d_f12_summary[, 3:5], 0)

d_f12_summary <- d_f12_summary[order(match(d_f12_summary$water_mass,
              c("LSWupper", "LSWintermediate","NEADW", "DSOW")),
              match(d_f12_summary$period,c("Early", "Middle", "Recent"))), ]
d_f12_summary

################
#sf6
d_sf6 <- subset(d_all, tracer == "sf6")
d_sf6_wide <- reshape(d_sf6,idvar = c("yr", "water_mass"),timevar = "scenario", direction = "wide")

d_sf6_wide$diff_80_90 <-
  abs(d_sf6_wide$Gamma.sat80 - d_sf6_wide$Gamma.sat90)
d_sf6_wide$diff_80_100 <-
  abs(d_sf6_wide$Gamma.sat80 - d_sf6_wide$Gamma.sat100)
d_sf6_wide$diff_80_tv <-
  abs(d_sf6_wide$Gamma.sat80 - d_sf6_wide$Gamma.sf6_model)
d_sf6_wide$diff_80_tv_cfc <-
  abs(d_sf6_wide$Gamma.sat80 - d_sf6_wide$Gamma.sf6_model_trans)
d_sf6_summary <- aggregate(cbind(diff_80_90, diff_80_100, diff_80_tv,diff_80_tv_cfc) ~ water_mass,
  data = d_sf6_wide,FUN = mean, na.rm = TRUE)
d_sf6_summary$n <- aggregate(yr ~ water_mass,data = d_sf6_wide,FUN = length)$yr
d_sf6_summary[, 2:6] <- round(d_sf6_summary[, 2:6], 0)
d_sf6_summary
