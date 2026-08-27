# darlene.childs@dfo-mpo.gc.ca
# April 2026
# Timeseries plot for do for different water masses using ocads data

rm(list = ls())
library(oce)
library(dplyr)

#compiled from 00_readinOCADS_tracer_o2 script
d <- read.csv("data/processed/ocads_clean_o2.csv", stringsAsFactors = F)
d$yr <- substr(d$DATE,1,4)
#find NEADW
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)

neadw <- d[which(d$LATITUDE > 56 & d$LATITUDE <60),]
neadw <- neadw[which(neadw$sigma2 > 36.965 & neadw$sigma2 < 37.015),]

neadw_ave_ocads <- mean(neadw$OXYGEN)
neadw_sd_ocads <- sd(neadw$OXYGEN)

uyear <- unique(d$yr)
s_ne = NULL

for (yr in uyear){
  
  e <- neadw[neadw$yr == yr, ]
  
  mean <- mean(e$OXYGEN, na.rm = TRUE)
  sd  <- sd(e$OXYGEN, na.rm = TRUE)
  anomaly  <- mean - neadw_ave_ocads
  n <- length(e$EXPOCODE)
  e_df <- data.frame(year = yr,
                     mean = mean,
                     sd = sd,
                     anomaly = anomaly,
                     n = n)
  
  s_ne <- rbind(s_ne, e_df)
}
s_ne <- s_ne[order(s_ne$year), ]

#find NvLSW

nvlsw <- d[d$LATITUDE > 56 & d$LATITUDE <60,]
nvlsw <- nvlsw[nvlsw$CTDPRS > 150 & nvlsw$CTDPRS < 500,]

nvlsw_ave_ocads <- mean(nvlsw$OXYGEN)
nvlsw_sd_ocads <- sd(nvlsw$OXYGEN)


s_nv = NULL

for (yr in uyear){
  
  e <- nvlsw[nvlsw$yr == yr, ]
  
  mean <- mean(e$OXYGEN, na.rm = TRUE)
  sd  <- sd(e$OXYGEN, na.rm = TRUE)
  anomaly  <- mean - nvlsw_ave_ocads
  n <- length(e$EXPOCODE)
  e_df <- data.frame(year = yr,
                     mean = mean,
                     sd = sd,
                     anomaly = anomaly,
                     n = n)
  
  s_nv <- rbind(s_nv, e_df)
}
s_nv <- s_nv[order(s_nv$year), ]

s_nv$year <- as.numeric(as.character(s_nv$year))
s_ne$year <- as.numeric(as.character(s_ne$year))

###  plot on one panel 
half_sd <- s_nv$sd/2
ulim <- s_nv$mean+half_sd
llim <- s_nv$mean-half_sd

plot(s_nv$year,s_nv$mean, type = "both", pch = 19, ylim = c(260,320), xlim = c(1990, 2026), 
     main = "Dissolved Oxygen Timeseries", ylab = "[DO] (umol kg-1)", xlab = "year")
arrows(s_nv$year,llim, s_nv$year,ulim, angle = 90, code = 3, length = 0.05)
lines(c(1992, 2025), c(nvlsw_ave_ocads, nvlsw_ave_ocads), col = "red", lwd = 1,lty = 2)

points(s_ne$year,s_ne$mean, type = "both", pch = 19,col = "blue")
half_sd <- s_ne$sd/2
ulim <- s_ne$mean+half_sd
llim <- s_ne$mean-half_sd
arrows(s_ne$year,llim, s_ne$year,ulim, angle = 90, code = 3, length = 0.05, col = "blue")
lines(c(1992, 2025), c(neadw_ave_ocads, neadw_ave_ocads), col = "red", lwd = 1,lty = 2)

legend("topright",
       legend = c("NvLSW - 150<depth<500m, 56<Lat<59.1", 
                  "NEADW - 36.96< σ2<37.1, 56<Lat<60", 
                  "Climatology - mean 1992:2025"),
       pch = c(19),
       col = c("black", "blue", "red"),
       bty = "n")
