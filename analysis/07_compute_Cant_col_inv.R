# ==========================================================
# Script: 07_compute_Cant_col_inv.R
#
# Project:  ttd
# Purpose:  Compute Anthropogenic Carbon column inventories from previously calculated Cant: 
#       1. Cant concentrations are interpolated using objective mapping onto a standard grid (spatial resolution = 5km)
#           for the centre Labrador sea 
#       2. Gridded values of Cand were horixonatally averaged for for 5 m depth intervals
#       3. Average Cant profile was then integrated vertically to obtain column inventory (mol m-2)
# 
# ==========================================================
library(oce)
library(fields)

tr <- "CFC12"

if(tr== "CFC12"){
  d <- read.csv("data/results/f12_80gamma_cant.csv", stringsAsFactors = F)
} else if(tr== "SF6"){
  d <- read.csv("data/results/sf6_80gamma_cant.csv", stringsAsFactors = F)
}

d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS)
d$rho <- swRho(d$CTDSAL,d$theta,d$CTDPRS)

# get central labrador sea
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60 & d$LONGITUDE > -54.5 & d$LONGITUDE < -45, ]

uyear <- unique(d$yr)
s <- NULL
i <- uyear[8]
for (i in uyear){
  e <- d[d$yr==i,]  
  
  # define grid 
  grid <- expand.grid(lat = seq(56.1,60,by=0.05), depth = seq(0,3600,by=5))
  
  # interpolate Cant profiles in lsw centre
  fit <- Tps(x = cbind(e$LATITUDE, e$CTDPRS),Y = e$Cant)
  grid$Cant_map <- predict(fit,cbind(grid$lat, grid$depth))
  z.matrix <- matrix(grid$Cant_map,nrow = length(unique(grid$lat)),ncol = length(unique(grid$depth)))
  
  # interpolate rho
  fit_rho <- Tps(x = cbind(e$LATITUDE, e$CTDPRS),Y = e$rho)
  grid$rho_map <- predict(fit_rho,cbind(grid$lat, grid$depth))  # grid$cant_map and grid$rho_map align point by point
  rho.matrix <- matrix(grid$rho_map,nrow = length(unique(grid$lat)),ncol = length(unique(grid$depth)))
  
  # compute mean profile for Cant and rho
  Cant_mean <- colMeans(z.matrix, na.rm=TRUE)/1e6
  rho_mean  <- colMeans(rho.matrix, na.rm=TRUE)
  dz <- 5
  
  Cant_col_inv <- sum(Cant_mean * rho_mean * dz,  na.rm = TRUE)
  
  f <- c(i, Cant_col_inv)
  s <- rbind(s,f)
  }
s <- as.data.frame(s)

if(tr== "CFC12"){
  write.csv(s, "data/results/f12_80gamma_cant_inv.csv", row.names = F)
} else if(tr== "SF6"){
  write.csv(s, "data/results/sf6_80gamma_cant_inv.csv", row.names = F)
}









     