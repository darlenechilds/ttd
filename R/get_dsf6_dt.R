# ==========================================================
# Function: get_dsf6_dt.R()
# Project: ttd
# Purpose: Calculate sf6 first derivative of the atmospheric input function 
# ==========================================================

get_dsf6_dt <- function(atm_sf6){
  atm_sf6$yr <- floor(atm_sf6$YEAR)
  annual <- aggregate(SF6 ~ yr,
                      data = atm_sf6,
                      FUN = mean)
  annual$dc_dt <- c(NA, diff(annual$SF6) / diff(annual$yr))
  
  annual
}