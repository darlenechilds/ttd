# ==========================================================
# Script: 07_compute_Cant.R
#
# Project:  ttd
# Purpose:  Compute Anthropogenic Carbon in the ocean using the convolve function, atmpspheric CO2 mixing ratios, 
#       carbonate parameters 
# 
# Notes:   for now TA is obtained through the regional relationship with salinity; ta = 41.25 * Sal + 862.41 (raimondi et al., 2023)
# ==========================================================

source("R/get_IYs_TS.r")
source("R/ttd.r")
source("R/compute_Cxt.r")
source("R/compute_pco2_input.r")
library(zoo)
library(seacarb)

d <- read.csv("data/results/sf6_gamma.csv")  
co2_atm <- read.csv("data/processed/noaa_pco2_atm.csv", stringsAsFactors = F)
e <- get_IYs_TS()

co2_atm <- compute_pco2_input(co2_atm,e)  # dic_Cant umol per kg

cO_fun <- approxfun(co2_atm$year, co2_atm$dic_cant, rule = 1)   #function to approx dic_cant between yrs

ratio <- 1.8



uyr <- unique(d$yr)
s <- NULL
# j <- uyr[11]
for (j in uyr){
  f <- d[d$yr==j,]
  Gamma <- f$Gamma
  Delta <- ratio * Gamma
  
  f$Cant <- sapply(1:length(Gamma), function(i) {
  compute_Cxt(
    t = j,
    Gamma = Gamma[i],
    Delta = Delta[i],
    C0_fun = cO_fun)})
  
  s <- rbind.data.frame(s, f)
}

#verify with LR2023
# lr <- read.csv("archive/data/processed/Cant_2006.csv")
# s_yr <- s[s$yr==2006,]
# plot(lr$Cant,-lr$CTDPRS)
# points(s_yr$Cant,-s_yr$CTDPRS, col = "red")
# 
write.csv(s, "data/results/sf6_cant.csv", row.names = F)
