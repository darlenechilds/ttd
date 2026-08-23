# ==========================================================
# Script: 05_col_inventory_obs.R
#
# Project:  ttd
# Purpose: compute inventories for observations, sf6, f12, o2 for 
#   the central Labrador sea (>3300m), 
# Method;  obs. are objectively mapped onto a standard grid (spatial res. 5km), 
#   these were averaged horizontally for 5 m intervals,
#   an average profile was then integrated vertically to obtain column inventories
# ==========================================================
library(akima)
library(fields)
library(oce)

source("R/compute_inventory_year.r")

# load tracer data
d_f12 <- read.csv("data/processed/ocads_clean_f12.csv")
d_f12$yr <- as.numeric(substr(d_f12$DATE,1,4))
d_sf6 <- read.csv("data/processed/ocads_clean_sf6.csv")
d_sf6$yr <- as.numeric(substr(d_sf6$DATE,1,4))
d_o2 <- read.csv("data/processed/ocads_clean_o2.csv")
d_o2$yr <- as.numeric(substr(d_o2$DATE,1,4))

d <- d_f12
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS)
d$rho <- swRho(d$CTDSAL,d$theta,d$CTDPRS)

# get central labrador sea
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60 & d$LONGITUDE > -54.5 & d$LONGITUDE < -45, ]

#remove surf... for o2
d <- d[d$CTDPRS>200,]

uyr <- unique(d$yr)
s <- NULL
i <- uyr[8]
for (i in uyr){
  e <- d[d$yr==i,]  
  
  # define grid 
  grid <- expand.grid(lat = seq(56.1,60,by=0.05), depth = seq(0,3600,by=5))
  
  # interpolate Cant profiles in lsw centre
  fit <- Tps(x = cbind(e$LATITUDE, e$CTDPRS),Y = e$OXYGEN)
  grid$o2_map <- predict(fit,cbind(grid$lat, grid$depth))
  z.matrix <- matrix(grid$o2_map,nrow = length(unique(grid$lat)),ncol = length(unique(grid$depth)))
  
  # interpolate rho
  fit_rho <- Tps(x = cbind(e$LATITUDE, e$CTDPRS),Y = e$rho)
  grid$rho_map <- predict(fit_rho,cbind(grid$lat, grid$depth))  # grid$cant_map and grid$rho_map align point by point
  rho.matrix <- matrix(grid$rho_map,nrow = length(unique(grid$lat)),ncol = length(unique(grid$depth)))
  
  # compute mean profile for Cant and rho
  o2_mean <- colMeans(z.matrix, na.rm=TRUE)/1e6
  rho_mean  <- colMeans(rho.matrix, na.rm=TRUE)
  dz <- 5
  
  o2_col_inv <- sum(o2_mean * rho_mean * dz,  na.rm = TRUE)
  
  f <- c(i, o2_col_inv)
  s <- rbind(s,f)
}


s <- as.data.frame(s)
s <- s[order(s$V1),]
s <- s[!s$V1==2020,]

plot(s$V1,s$V2,pch = 16, type = "b", main = "O2 Column inventory, 200m-btm, lat_mean_bw: 56-60",
     ylab = "Inv. O2 (umol m-2)", xlab = "Year", ylim = c(1000,1200))


# write.csv(s,"data/results/col_inv_o2.csv")
