 # ==========================================================
# Function: plot_conc.R
#
# Project:  ttd
# Purpose: plot conc for the timeseries for each water mass for the LSWcentre
#       surf = 1-200 dbar   
#       lsw_int = 200 - 2000 dbar  - for now later use  LSW = >200m - LSWsigma2
#                                                       $ DIW = LSWsigma2 > sigma2 < 36.96
#       NEADW = 36.96 > sigma2 <  37.1
#       DSOW = bottom 200m
# 
# ==========================================================

 plot_conc <- function(d, tracer){
   
   ylab <- switch(
     tracer,
     "SF6"    = expression(SF[6]~"(fmol kg"^{-1}*")"),
     "CFC12"  = expression("CFC-12 (pmol kg"^{-1}*")"),
     "OXYGEN" = expression(O[2]~"(µmol kg"^{-1}*")"), 
     # "AOUR"  = expression(AOUR~"(µmol kg"^{-1} yr^{-1}*")")
     "AOUR" = expression(AOUR ~ "(" * mu * "mol kg"^{-1} ~ "yr"^{-1} * ")")
     )
   
   ylim <- switch(
     tracer,
     "SF6"    = c(0, 5),
     "CFC12"  = c(0, 4),
     "OXYGEN" = c(250, 350),
     "AOUR" = c(-25, 25)
   )
   
   d$yr <- substr(d$DATE,1,4)
   
   # o2 data limited during the covid 2020 mission
   if (tracer %in% c("OXYGEN", "AOUR")) {
     d <- d[d$yr != "2020", ]
   }
     
   # get lsw centre
   d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
   d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
   
   # compute sigma2
   d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
   d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)
   
   #get water masses
   surf <- d[d$CTDPRS > 10 & d$CTDPRS < 200,]
   lsw_int <- d[d$CTDPRS > 200 & d$CTDPRS < 2000,]
   neadw <- d[d$sigma2 > 36.965 & d$sigma2 < 37.015,]
   dsow <- d[d$CTDPRS > 3480,]
   
   #means for each water mass for each year
   # surf_ave <- aggregate(SF6 ~ yr, data = surf, FUN = mean)
   surf_ave <- aggregate(reformulate("yr", response = tracer), data = surf, FUN = mean)
   lsw_int_ave <- aggregate(reformulate("yr", response = tracer), data = lsw_int, FUN = mean)
   neadw_ave <- aggregate(reformulate("yr", response = tracer), data = neadw, FUN = mean)
   dsow_ave <- aggregate(reformulate("yr", response = tracer), data = dsow, FUN = mean)
   
   
   
   
   #plot each water mass
   plot(surf_ave$yr,surf_ave[[tracer]], ylim = ylim, xlim = c(1991,2026), pch = 16, type = "b", xlab = "Year", ylab = ylab)
   deep_conv_yrs()
   
   points(lsw_int_ave$yr,lsw_int_ave[[tracer]], col = "blue", pch = 16, type = "b")
   points(neadw_ave$yr,neadw_ave[[tracer]], col = "darkgreen", pch = 16, type = "b")
   points(dsow_ave$yr,dsow_ave[[tracer]], col = "darkred", pch = 16, type = "b")
   
   if (tracer %in% c("SF6","OXYGEN", "AOUR")) {
     
   legend("bottomleft",
          legend = c("Surface", "LSW intermediate", "NEADW", "DSOW"),
          col = c("black", "blue", "darkgreen", "darkred"),
          pch = 16, 
          bty = "n",cex = 0.75)
   }
 }
 
 