# ==========================================================
# Function: get_lsw_f12sat()
# Project: ttd
# Purpose: Calculate % saturation for f12 for the lsw 200-2000
# input: data/processed/ocads_clean_f12.csv
# ==========================================================

get_lsw_f12sat <- function(f12) {
  
  atm_f12$yr <- floor(atm_f12$YEAR)
  
  f12$yr <- substr(f12$DATE,1,4)
  f12$SA <- gsw_SA_from_SP(f12$CTDSAL, f12$CTDPRS, f12$LONGITUDE, f12$LATITUDE)
  f12$CT <- gsw_CT_from_t(f12$SA, f12$CTDTMP, f12$CTDPRS)
  
  uyr <- unique(f12$yr)
  s <- NULL
  
  for (i in uyr){
    lsw <- f12[f12$yr == i &
               f12$LATITUDE > 56 & f12$LATITUDE < 59.1 &
               f12$CTDPRS > 200 &
               f12$CTDPRS < 2000, ]
    
    f12_air <- atm_f12[atm_f12$yr==i,]
    f12_air_ppt <- mean(f12_air$CFC12) #ppt
    lsw$f12_air <- rep(f12_air_ppt,length(lsw$EXPOCODE))
    s <- rbind.data.frame(s,lsw)
  }
  
  s$f12_f <-f12_solubility(s$CT,s$SA)
  s$f12_C_star <- s$f12_f*(s$f12_air/ 1e12)*1e12
  s$f12_sat <- s$CFC12/s$f12_C_star*100
  
  
  obs_sat <- aggregate(f12_sat ~ yr, data = s, mean, na.rm = TRUE)
  return(obs_sat)
  
}