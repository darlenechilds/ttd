# profiles from centre lab sea
rm(list = ls())

d <- read.csv("data/processed/ocads_clean_sf6_woutadj.csv")
d$yr <- substr(d$DATE,1,4)
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)

d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
# plot(d$LONGITUDE,d$LATITUDE)

#compare suspect years; 2022, 2023 and 2026 to 2020, 2024, 2025, 2019
uyear <- as.numeric(unique(d$yr))

d_g_ind <- c(2020,2019,2022,2024, 2025)
d_good <- d[d$yr %in% d_g_ind,]
d_2026 <- d[d$yr==2023,]

i <- uyear[2]
for (i in uyear){
  e <- d[d$yr==i,]
  plot(d$SF6,-d$CTDPRS, pch = 16, xlim = c(0,5), 
       main = "SF6 profiles from centre Labrador Sea",
       col = "grey", ylab = c("Pressure (dbar)"), xlab = c("cfc12 (pmol kg-1)"))
  
  points(e$SF6,-e$CTDPRS, pch = 16, col = "darkgreen")
  

  legend("topleft",pch = 16, col = "darkgreen", legend = i)
        
}

legend("topleft",
       legend = c("2019, 2020, 2022, 2023, 2024,2025", "2026"),
       pch = 16,
       col = c("grey","darkgreen"), cex = 0.75)
