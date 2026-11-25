# ==========================================================
# Script: 00_uncertainty_analysis_mixing.R
#
# Project:  ttd
# Purpose:  look at profiles from the lsw centre over the decades with d
# differing mixing ratios 
# ==========================================================

# #libraries
# library(oce)
source("R/ttd.r")
source("R/compute_Cxt.r")
source("R/build_lookup_table.r")
source("R/estimate_gamma.r")

#atm data
cO<- read.csv("data/intermed/recon_surf_history_sat80.csv")

#approx function
cO_fun_xeff_f12 <- approxfun(cO$yr, cO$CFC12, rule = 1)  
cO_fun_xeff_sf6 <- approxfun(cO$yr, cO$SF6, rule = 1)  

# tracer data
d_f12 <- read.csv("data/processed/ocads_clean_f12.csv")
d_f12$yr <- as.numeric(substr(d_f12$DATE,1,4))
d_sf6 <- read.csv("data/processed/ocads_clean_sf6.csv")
d_sf6$yr <- as.numeric(substr(d_sf6$DATE,1,4))

# get lsw centre
d_f12c <- subset(d_f12, LATITUDE > 56 & LATITUDE < 60 & LONGITUDE > -54.5 & LONGITUDE < -45)
d_sf6c <- subset(d_sf6, LATITUDE > 56 & LATITUDE < 60 & LONGITUDE > -54.5 & LONGITUDE < -45)

# compute gamma for different ratios
ratios <- c(1.0, 1.2, 1.6, 1.8, 2.0)
f12_all <- do.call(rbind, lapply(ratios, function(r) {
  e <- estimate_gamma(d_f12c, "CFC12", ratio = r)
  e$ratio <- r
  e
}))

sf6_all <- do.call(rbind, lapply(ratios, function(r) {
  e <- estimate_gamma(d_sf6c, "SF6", ratio = r)
  e$ratio <- r
  e
}))

par(mfrow = c(3, 2),  oma = c(4, 4, 5, 4), mar = c(2,2,2,2))
pch_vals <- c(15, 17, 18, 19, 20)

#1999 - CFC12
d_f12yr <- f12_all[f12_all$yr==1999,]
# get depth bins
depth_breaks <- c(200, 500, 1000, 1500, 2000, 2500, 3000, 3500)
d_f12yr$depth_bin <- cut(d_f12yr$CTDPRS,breaks = depth_breaks,include.lowest = TRUE)
# get gamma means for the bins
f12_mean <- aggregate(Gamma ~ ratio + depth_bin,data = d_f12yr, FUN = mean, na.rm = TRUE)
# order bins
f12_mean$depth_bin <- factor(f12_mean$depth_bin,levels = levels(d_f12yr$depth_bin))
#assign depths
f12_mean$depth <- c(350, 750, 1250, 1750, 2250, 2750)[as.numeric(f12_mean$depth_bin)]
#plot
plot(NA,xlim = c(0, 150), ylim = c(3000, 200),  main = "1999", ylab = "", xlab = "")
for (i in seq_along(ratios)) {
  e <- f12_mean[f12_mean$ratio == ratios[i], ]
  e <- e[order(e$depth), ]
  lines(e$Gamma, e$depth, type = "b",col = "black", pch = pch_vals[i])}
legend("topright", legend = ratios, col = "black", pch = pch_vals, lty = 1, title = expression(Delta/Gamma), bty = "n", cex = 0.8)

#because there is no sf6 this year
plot.new()

#2012 - CFC12
d_f12yr <- f12_all[f12_all$yr==2012,]
d_f12yr$depth_bin <- cut(d_f12yr$CTDPRS,breaks = depth_breaks,include.lowest = TRUE)
f12_mean <- aggregate(Gamma ~ ratio + depth_bin,data = d_f12yr, FUN = mean, na.rm = TRUE)
f12_mean$depth_bin <- factor(f12_mean$depth_bin,levels = levels(d_f12yr$depth_bin))
f12_mean$depth <- c(350, 750, 1250, 1750, 2250, 2750)[as.numeric(f12_mean$depth_bin)]
plot(NA,xlim = c(0, 150), ylim = c(3000, 200),  main = "2012", ylab = "", xlab = "")
for (i in seq_along(ratios)) {
  e <- f12_mean[f12_mean$ratio == ratios[i], ]
  e <- e[order(e$depth), ]
  lines(e$Gamma, e$depth, type = "b",col = "black", pch = pch_vals[i])}

#2018 - SF6
d_sf6yr <- sf6_all[sf6_all$yr==2018,]
d_sf6yr$depth_bin <- cut(d_sf6yr$CTDPRS,breaks = depth_breaks,include.lowest = TRUE)
sf6_mean <- aggregate(Gamma ~ ratio + depth_bin,data = d_sf6yr, FUN = mean, na.rm = TRUE)
sf6_mean$depth_bin <- factor(sf6_mean$depth_bin,levels = levels(d_sf6yr$depth_bin))
sf6_mean$depth <- c(350, 750, 1250, 1750, 2250, 2750)[as.numeric(sf6_mean$depth_bin)]
plot(NA,xlim = c(0, 150), ylim = c(3000, 200),  main = "2018", ylab = "", xlab = "")
for (i in seq_along(ratios)) {
  e <- sf6_mean[sf6_mean$ratio == ratios[i], ]
  e <- e[order(e$depth), ]
  lines(e$Gamma, e$depth, type = "b",col = "black", pch = pch_vals[i])}

#2025
d_f12yr <- f12_all[f12_all$yr==2025,]
d_f12yr$depth_bin <- cut(d_f12yr$CTDPRS,breaks = depth_breaks,include.lowest = TRUE)
f12_mean <- aggregate(Gamma ~ ratio + depth_bin,data = d_f12yr, FUN = mean, na.rm = TRUE)
f12_mean$depth_bin <- factor(f12_mean$depth_bin,levels = levels(d_f12yr$depth_bin))
f12_mean$depth <- c(350, 750, 1250, 1750, 2250, 2750)[as.numeric(f12_mean$depth_bin)]
plot(NA,xlim = c(0, 150), ylim = c(3000, 200),  main = "2025", ylab = "", xlab = "")
for (i in seq_along(ratios)) {
  e <- f12_mean[f12_mean$ratio == ratios[i], ]
  e <- e[order(e$depth), ]
  lines(e$Gamma, e$depth, type = "b",col = "black", pch = pch_vals[i])}

#2025 - SF6
d_sf6yr <- sf6_all[sf6_all$yr==2025,]
d_sf6yr$depth_bin <- cut(d_sf6yr$CTDPRS,breaks = depth_breaks,include.lowest = TRUE)
sf6_mean <- aggregate(Gamma ~ ratio + depth_bin,data = d_sf6yr, FUN = mean, na.rm = TRUE)
sf6_mean$depth_bin <- factor(sf6_mean$depth_bin,levels = levels(d_sf6yr$depth_bin))
sf6_mean$depth <- c(350, 750, 1250, 1750, 2250, 2750)[as.numeric(sf6_mean$depth_bin)]
plot(NA,xlim = c(0, 150), ylim = c(3000, 200),  main = "2025", ylab = "", xlab = "")
for (i in seq_along(ratios)) {
  e <- sf6_mean[sf6_mean$ratio == ratios[i], ]
  e <- e[order(e$depth), ]
  lines(e$Gamma, e$depth, type = "b",col = "black", pch = pch_vals[i])}

mtext("Mean age (years)", side = 1, outer = TRUE, line = 2)
mtext("Pressure (dbar)", side = 2, outer = TRUE, line = 2)
# mtext(bquote(Gamma["CFC"]), side = 3, outer = TRUE, line = 2, cex = 1.8)

mtext(bquote(Gamma["CFC12"]),side = 3, outer = TRUE, at = 0.25, line = 2, cex = 1.8)
mtext(bquote(Gamma["SF6"]), side = 3, outer = TRUE, at = 0.75, line = 2, cex = 1.8)

