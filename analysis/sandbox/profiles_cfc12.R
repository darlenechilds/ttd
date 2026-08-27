# profiles from centre lab sea
rm(list = ls())

d <- read.csv("data/processed/ocads_clean_f12_woutadj.csv")
d$yr <- substr(d$DATE,1,4)
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)


d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
# plot(d$LONGITUDE,d$LATITUDE)

#compare suspect years; 2022, 2023 and 2026 to 2020, 2024, 2025, 2019
uyear <- as.numeric(unique(d$yr))

d_g_ind <- c(2020,2019, 2024, 2025)
d_good <- d[d$yr %in% d_g_ind,]
d_s_ind <- c(2022, 2023, 2026)
d_suspect <- d[d$yr %in% d_s_ind,]
d_2022 <- d[d$yr==2022,]
d_2023 <- d[d$yr==2023,]
d_2025 <- d[d$yr==2025,]
d_2026 <- d[d$yr==2026,]

plot(d_good$CFC12,-d_good$CTDPRS, pch = 16, xlim = c(1,3.5), 
     main = "CFC12 profiles from centre Labrador Sea",
     col = "grey", ylab = c("Pressure (dbar)"), xlab = c("cfc12 (pmol kg-1)"))
points(d_2022$CFC12,-d_2022$CTDPRS, pch = 16, col = "red")
points(d_2023$CFC12,-d_2023$CTDPRS, pch = 16, col = "blue")
# points(d_2025$CFC12,-d_2025$CTDPRS, pch = 16, col = "purple")
points(d_2026$CFC12,-d_2026$CTDPRS, pch = 16, col = "darkgreen")

# legend("topleft",
#        legend = c("2019, 2020, 2024, 2025", "2022","2023","2025","2026"),
#        pch = 16,
#        col = c("grey","red","blue","purple","darkgreen"), cex = 0.75)

legend("topleft",
       legend = c("2019, 2020, 2024, 2025", "2022","2023","2026"),
       pch = 16,
       col = c("grey","red","blue","darkgreen"), cex = 0.75)
