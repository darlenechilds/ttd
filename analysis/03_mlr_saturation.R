# ==========================================================
# Script:   03_mlr_saturation.R
# Project:  ttd
# Purpose:  Estimate historical tracer saturation using MLR
# Model: Observed saturation ~ atmospheric tracer growth rate + MLD
# Current tracer: CFC-12
# Output: data/intermed/tv_f12_saturation.csv
# ==========================================================

library(oce)
source("R/f12_solubility.r")
source("R/sf6_solubility.r")
source("R/get_lsw_f12sat.r")
source("R/get_lsw_sf6sat.r")
source("R/get_df12_dt.r")

# 1. read data
atm_f12 <- read.csv("data/processed/noaa_f12_atm.csv")
atm_sf6 <- read.csv("data/processed/noaa_sf6_atm.csv")

f12 <- read.csv("data/processed/ocads_clean_f12.csv")
sf6 <- read.csv("data/processed/ocads_clean_sf6.csv")

# Observed saturation in the Labrador Sea  # lsw = 200-2000 alternates include; IY sigma2, Gou et al 2024/2020
sat_f12_obs <- get_lsw_f12sat(f12)  
sat_sf6_obs <- get_lsw_sf6sat(sf6)  

# compare with Raimondi et al., 2023
# sat_dig <- read.csv("archive/data/raw/Raimondi_obs_f12_sat_Fig2.csv")
# sat_f12_obs <- sat_dig[c("yr","obs_f12_sat")]
# names(sat_f12_obs) <- c("yr","f12_sat")
# sat_f12_obs$yr <- floor(sat_f12_obs$yr)
# plot(sat_dig$yr,sat_dig$obs_f12_sat, ylim = c(40,110))
# points(sat_f12_obs$yr,sat_f12_obs$f12_sat, col = "blue")

# Atmospheric CFC-12 growth rate
f12_dt <- get_df12_dt(atm_f12)

# Mixed-layer depth used to fit the model
mld <- read.csv("archive/data/raw/mld_Fig4_Yashayaev2024.csv")
mld$yr <- floor(mld$x)

# MLD4 model from Raimondi et al., 2023, Fig S2
mld4 <- read.csv("archive/data/raw/Raimondi_MLD_S2.csv", header = F)
names(mld4) <- c("yr","mld")

# 2. Fit the saturation model 
# Combine observed saturation, atmospheric growth rate and MLD
# d <- merge(sat_f12_obs, f12_dt, by = "yr", all.x = TRUE)
# d <- merge(d, mld, by = "yr", all.x = TRUE)
# d <- d[c("yr", "f12_sat", "dc_dt", "y")]

# Fit multiple linear regression
# model_f12 <- lm(f12_sat ~ dc_dt + y, data = d)

# summary(model_f12)

# 3. Predict historical saturation 
# Combine MLD and atmospheric growth rate
# pred <- merge(mld4, f12_dt, by = "yr")

# Predict saturation using the fitted model
# pred$f12_sat_mod <- predict(model_f12, newdata = data.frame(dc_dt = pred$dc_dt, y = pred$mld))

# 4. Plot
# plot(pred$yr, pred$f12_sat_mod,
#   type = "l",  ylim = c(30, 110),  xlab = "Year",
#   ylab = "CFC-12 saturation (%)",  main = "Estimated CFC-12 saturation")
# points(sat_f12_obs$yr, sat_f12_obs$f12_sat, col = "blue", pch = 16)
# legend("topleft", legend = c("Model estimate", "Observed saturation"),
#   col = c("black", "blue"), lty = c(1, NA), pch = c(NA, 16),  bty = "n")

# 5. Save output 
# write.csv(pred[c("yr", "f12_sat_mod")],
#   "data/intermed/tv_f12_saturation.csv", row.names = FALSE)


#-------------------------------
# using tracer function 
source("R/fit_tracer_saturation.r")

tracer <- "f12"
sat_obs <- sat_f12_obs
dc_dt <- f12_dt
mld_fit <- mld
mld_pred <- mld4
sat_col <- "f12_sat"
mld_fit_col <- "y"
mld_pred_col <- "mld"
output_file <- "data/intermed/tv_f12_saturation_function.csv"


result_f12 <- fit_tracer_saturation(
  tracer = "f12",
  sat_obs = sat_f12_obs,
  dc_dt = f12_dt,
  mld_fit = mld,
  mld_pred = mld4,
  sat_col = "f12_sat",
  mld_fit_col = "y",
  mld_pred_col = "mld",
  output_file = "data/intermed/tv_f12_saturation.csv"
)

# 1. Look at the fitted model
result_f12$model
# 2. See the data used to fit it
head(result_f12$fit_data)
# 3. See the predicted saturation
head(result_f12$predictions)

# Conceptual example: Approach B
coef_f12 <- coef(result_f12$model)
pred_sf6$sf6_sat_transferred <- coef_f12["(Intercept)"] + coef_f12["dc_dt"] * pred_sf6$dc_dt + coef_f12["mld"] * pred_sf6$mld


