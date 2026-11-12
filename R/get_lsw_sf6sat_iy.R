# ==========================================================
# Function: get_lsw_sf6sat()
# Project: ttd
# Purpose: Calculate % saturation for sf6 for the lsw 200-2000
# input: data/processed/ocads_clean_sf6.csv
# ==========================================================

get_lsw_sf6sat <- function(sf6) {
  
  atm_sf6$yr <- floor(atm_sf6$YEAR)
  
  # from LRs supporting material table S3
  lsw_sigma <- data.frame(
    year = c(1986, 1992, 1993, 1994, 1995, 1996, 1997, 1998, 1999, 2000,
             2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010,
             2011, 2012, 2013, 2014, 2015, 2016),
    sigma2 = c(36.910, 36.943, 36.952, 36.953, 36.942, 36.931, 36.913, 36.893,
               36.870, 36.875, 36.887, 36.885, 36.887, 36.881, 36.868, 36.864,
               36.842, 36.874, 36.860, 36.817, 36.823, 36.852, 36.850, 36.860,
               36.879, 36.896))
  
  sf6$yr <- substr(sf6$DATE,1,4)
  sf6$SA <- gsw_SA_from_SP(sf6$CTDSAL, sf6$CTDPRS, sf6$LONGITUDE, sf6$LATITUDE)
  sf6$CT <- gsw_CT_from_t(sf6$SA, sf6$CTDTMP, sf6$CTDPRS)
  sf6$sigma2 <- gsw_sigma2(sf6$SA,sf6$CT)
  
  uyr <- unique(sf6$yr)
  s <- NULL
  
  for (i in uyr[1:5]){
    sigma_cut <- lsw_sigma$sigma2[lsw_sigma$year == i]
    
    lsw <- sf6[sf6$yr == i &
                 sf6$LATITUDE > 56 & sf6$LATITUDE < 59.1 &
                 sf6$CTDPRS > 200 &
                 sf6$sigma2 < sigma_cut, ]
    
    sf6_air <- atm_sf6[atm_sf6$yr==i,]
    sf6_air_ppt <- mean(sf6_air$SF6) #ppt
    lsw$sf6_air <- rep(sf6_air_ppt,length(lsw$EXPOCODE))
    s <- rbind.data.frame(s,lsw)
  }
  
  s$sf6_f <-sf6_solubility(s$CT,s$SA)
  s$sf6_C_star <- s$sf6_f*(s$sf6_air/ 1e12)*1e15
  s$sf6_sat <- s$SF6/s$sf6_C_star*100
  
  
  obs_sat <- aggregate(sf6_sat ~ yr, data = s, mean, na.rm = TRUE)
  return(obs_sat)
  
}