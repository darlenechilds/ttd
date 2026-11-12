
get_water_masses <- function(file, scenario) {
  
  d <- read.csv(file)
  
  # Compute density
  d$theta <- swTheta(d$CTDSAL, d$CTDTMP, d$CTDPRS,referencePressure = 0)
  d$sigma2 <- swSigma2(d$CTDSAL, d$theta, d$CTDPRS)
  d$sigma0 <- swSigma0(d$CTDSAL, d$theta, d$CTDPRS)
  
  # get lsw centre
  d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
  d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
  
  
  # Define water masses
  surf <- d[d$CTDPRS > 10 & d$CTDPRS < 200, ]
  lsw_int <- d[d$CTDPRS > 200 & d$CTDPRS < 2000, ]
  neadw <- d[d$sigma2 > 36.965 & d$sigma2 < 37.015, ]
  dsow <- d[d$CTDPRS > 3480, ]
  
  # Calculate annual mean gamma
  surf_ave <- aggregate(Gamma ~ yr, data = surf, FUN = mean)
  lsw_int_ave <- aggregate(Gamma ~ yr, data = lsw_int, FUN = mean)
  neadw_ave <- aggregate(Gamma ~ yr, data = neadw, FUN = mean)
  dsow_ave <- aggregate(Gamma ~ yr, data = dsow, FUN = mean)
  
  # Label water masses
  surf_ave$water_mass <- "LSWupper"
  lsw_int_ave$water_mass <- "LSWintermediate"
  neadw_ave$water_mass <- "NEADW"
  dsow_ave$water_mass <- "DSOW"
  
  # Combine water masses
  gamma_ave <- rbind(
    surf_ave, lsw_int_ave, neadw_ave, dsow_ave
  )
  
  # Label saturation scenario
  gamma_ave$scenario <- scenario
  
  return(gamma_ave)
}
