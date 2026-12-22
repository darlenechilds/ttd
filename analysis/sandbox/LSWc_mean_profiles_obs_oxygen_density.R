# ==========================================================
# Script: LSWc_mean_profiles_obs.R
#
# Project:  ttd
# Purpose: compute mean centre profile for the central
#          Labrador Sea and plot a time series
#
# Method: observations are objectively mapped onto a
#         standard grid (spatial res. 5 km), then averaged
#         horizontally for 5 m intervals.
# ==========================================================

library(akima)
library(fields)
library(oce)

# par(mfrow = c(2, 1),mar = c(2, 4, 0.5, 1),oma = c(0, 2, 0, 0))

d <- read.csv("data/processed/ocads_clean_o2.csv")
d <- d[d$CTDPRS>=200,]

d$yr <- as.numeric(substr(d$DATE, 1, 4))
d$theta <- swTheta(d$CTDSAL, d$CTDTMP, d$CTDPRS)
d$rho <- swRho(d$CTDSAL, d$theta, d$CTDPRS)
d <- d[order(d$yr),]

# Get central Labrador Sea
d <- d[d$LATITUDE > 56 &  d$LATITUDE < 60 & d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

d <- d[!d$yr==2020,]
d <- d[!d$yr==1992,]
# 
d1994 <- d[d$yr==1994,]
d1994$OXYGEN <- d1994$OXYGEN-4
d1996 <- d[d$yr==1996,]
d1996$OXYGEN <- d1996$OXYGEN-3
d2004 <- d[d$yr==2004,]
d2004$OXYGEN <- d2004$OXYGEN+8
d2005 <- d[d$yr==2005,]
d2005$OXYGEN <- d2005$OXYGEN+5
d2012 <- d[d$yr==2012,]
d2012$OXYGEN <- d2012$OXYGEN+4
d2023 <- d[d$yr==2023,]
d2023$OXYGEN <- d2023$OXYGEN-3

yrout <- c(1994,1996, 2004,2005,2012,2023)
d <- d[!d$yr %in% yrout,]
d <- rbind(d, d1994, d1996, d2004, d2005,d2012,d2023)
d <- d[order(d$yr),]

# Interpolate tracer onto standard grid
uyr <- sort(unique(d$yr))
s <- NULL
for (yr in uyr) {
  e <- d[d$yr == yr, ]
  # define grid
  grid <- expand.grid(lat = seq(56.1, 60, by = 0.05),depth = seq(200, 3600, by = 5))
  # interpolate tracer
  fit <- Tps(x = cbind(e$LATITUDE, e$CTDPRS),Y = e[["OXYGEN"]])
  grid$map <- predict(fit,cbind(grid$lat, grid$depth))
  # convert to matrix
  z.matrix <- matrix(grid$map,nrow = length(unique(grid$lat)),ncol = length(unique(grid$depth)))
  # compute mean profile
  tracer_mean <- colMeans(z.matrix, na.rm = TRUE  )
  # make output data frame
  f <- data.frame(yr = yr, pressure = unique(grid$depth),tracer = tracer_mean)
  s <- rbind(s, f)
}

# Make matrix for plotting
s <- s[order(s$yr, s$pressure), ]
tracer.matrix <- matrix(s$tracer,
                        nrow = length(unique(s$yr)),
                        ncol = length(unique(s$pressure)),
                        byrow = TRUE)

# Plot
# cols <- colorRampPalette(c("blue", "white", "red"))(25)
# cols <- colorRampPalette(c("#081d58","#225ea8","#41b6c4","#a1dab4","#ffffcc"))(100)
cols <- oceColorsVelocity(100)
# cols <- oceColorsTurbo(100)

units <- ("(umol kg-1)")
zlims = c(260, 320)

image.plot(
  x = unique(s$yr),
  y = unique(s$pressure),
  z = tracer.matrix,
  col = cols,
  xlab = "",
  ylab = "",
  # main = paste0(tr, " (", units, ")"),
  ylim = rev(range(s$pressure)),
  xlim = c(1993, 2026),
  zlim = zlims,
  # legend.lab = units,
  legend.shrink = 0.8
)

mtext(paste("O2 (Winkler)", units), side = 3, adj = 0, line = 0.4, font = 2, cex = 1.3)
# text(1992, 1500, "O2", cex = 1.2)

contour(
  x = unique(s$yr),
  y = unique(s$pressure),
  z = tracer.matrix,
  add = TRUE,
  col = "grey30",
  lwd = 0.6,
  lty = 1
)

# }

mtext("Pressure (dbar)", side = 2, outer = T, line = 1)
mtext("Year", side = 1, outer = T, line = 1)

# dev.off()

