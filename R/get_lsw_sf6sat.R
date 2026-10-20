# ==========================================================
# Function: get_lsw_sf6sat()
# Project: ttd
# Purpose: Calculate % saturation for sf6 for the lsw 200-2000
# input: data/processed/ocads_clean_sf6.csv
# ==========================================================

get_lsw_sf6sat <- function(sf6) {
  
  atm_sf6$yr <- floor(atm_sf6$YEAR)
  
  sf6$yr <- substr(sf6$DATE,1,4)
  sf6$SA <- gsw_SA_from_SP(sf6$CTDSAL, sf6$CTDPRS, sf6$LONGITUDE, sf6$LATITUDE)
  sf6$CT <- gsw_CT_from_t(sf6$SA, sf6$CTDTMP, sf6$CTDPRS)
  
  uyr <- unique(sf6$yr)
  s <- NULL
  
  for (i in uyr){
    lsw <- sf6[sf6$yr == i &
               sf6$LATITUDE > 56 & sf6$LATITUDE < 59.1 &
               sf6$CTDPRS > 200 &
               sf6$CTDPRS < 2000, ]
    
    sf6_air <- atm_sf6[atm_sf6$yr==i,]
    sf6_air_ppt <- mean(sf6_air$SF6) #ppt
    lsw$sf6_air <- rep(sf6_air_ppt,length(lsw$EXPOCODE))
    s <- rbind.data.frame(s,lsw)
  }
  
  s$sf6_f <-sf6_solubility(s$CT,s$SA)
  s$sf6_C_star <- s$sf6_f*(s$sf6_air/ 1e12)*1e12
  s$sf6_sat <- s$SF6/s$sf6_C_star*100
  
  
  obs_sat <- aggregate(sf6_sat ~ yr, data = s, mean, na.rm = TRUE)
  return(obs_sat)
  
}