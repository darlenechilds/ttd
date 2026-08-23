# plot atmospheric mixing ratios
rm(list = ls())
atm_f12 <- read.csv("data/processed/noaa_f12_atm.csv")
atm_sf6 <- read.csv("data/processed/noaa_sf6_atm.csv")

sf6 <- atm_sf6$SF6*100

plot(atm_f12$YEAR,atm_f12$CFC12, type = "l", ylim = c(0, 1300))
points(atm_sf6$YEAR,sf6, col = "blue", type = "l")
