# plot atmospheric mixing ratios
rm(list = ls())
atm_f12 <- read.csv("data/processed/noaa_f12_atm.csv")
atm_sf6 <- read.csv("data/processed/noaa_sf6_atm.csv")
atm_pco2 <- read.csv("data/processed/noaa_pco2_atm.csv")


sf6 <- atm_sf6$SF6*100

plot(atm_f12$YEAR,atm_f12$CFC12, type = "l", ylim = c(0, 1300), 
     ylab = "ppt", xlab = "year", main = "Atmos. Mixing Ratios")
points(atm_sf6$YEAR,sf6, col = "blue", type = "l")

legend("topleft", c("cfc12 (ppt)", "sf6 (ppt x 100"), 
         col = c("black", "blue"), pch = 16)


plot(atm_pco2$year, atm_pco2$mean, type = "l", ylim = c(320, 425), 
     ylab = "ppt", xlab = "year", main = "Atmpspheric pCO2")

