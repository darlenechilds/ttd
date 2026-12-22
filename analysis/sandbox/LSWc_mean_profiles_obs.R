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
png("output/LSWc_mean_profiles_timeseries_2.png", width = 1800, height = 1800, res = 200)
# par(mfrow = c(3, 1), mar = c(4, 4, 3, 1), oma = c(3, 3, 3, 1))
par(mfrow = c(3, 1),mar = c(3, 4, 2, 1),oma = c(4, 4, 0, 0),
    cex.axis = 1.2, cex.lab = 1.3)   # axis numbers)

# Choose tracer
tracer <- c( "CFC12","SF6" )

for (tr in tracer){

# Load tracer data
if (tr == "CFC12") {
  d <- read.csv("data/processed/ocads_clean_f12.csv")
  tracer_col <- "CFC12"
  
} else if (tr == "SF6") {
  d <- read.csv("data/processed/ocads_clean_sf6.csv")
  tracer_col <- "SF6"

} else if (tr == "O2") {
  d <- read.csv("data/processed/ocads_clean_o2.csv")
  d <- d[d$CTDPRS>=200,]
  tracer_col <- "OXYGEN"
}

d$yr <- as.numeric(substr(d$DATE, 1, 4))
d$theta <- swTheta(d$CTDSAL, d$CTDTMP, d$CTDPRS)
d$rho <- swRho(d$CTDSAL, d$theta, d$CTDPRS)

# Get central Labrador Sea
d <- d[d$LATITUDE > 56 &  d$LATITUDE < 60 & d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

# Remove 1992 
d <- d[!d$yr==1992,]

# Interpolate tracer onto standard grid
uyr <- sort(unique(d$yr))
s <- NULL
for (yr in uyr) {
  e <- d[d$yr == yr, ]
  # define grid
  grid <- expand.grid(lat = seq(56.1, 60, by = 0.05),depth = seq(0, 3600, by = 5))
  # interpolate tracer
  fit <- Tps(x = cbind(e$LATITUDE, e$CTDPRS),Y = e[[tracer_col]])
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
# cols <- rev(cmocean("deep")(100))
# cols <- colorRampPalette(c("#081d58","#225ea8","#41b6c4","#a1dab4","#ffffcc"))(100)
cols <- oceColorsVorticity(100)


if (tr == "CFC12") {
  units <- ("(pmol kg-1)")
  zlims = c(0, 4.5)
} else if (tr == "SF6") {
  units <- ("(fmol kg-1)")
  zlims = c(0, 5)
} else {
  units <- ("umol kg-1")
  zlims = c(270, 312)
}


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
  axes = F,
  # legend.lab = units,
  legend.shrink = 0.8
)
mtext(paste(tr, units), side = 3, adj = 0, line = 0.4, font = 2, cex = 1.3 )
# text(1995, 1500, tr, cex = 1.2)

contour(
  x = unique(s$yr),
  y = unique(s$pressure),
  z = tracer.matrix,
  add = TRUE,
  col = "grey30",
  lwd = 0.6,
  lty = 1
)
box()
axis(2)
}

# mtext("Pressure (dbar)", side = 2, outer = T, line = 1)
# mtext("Year", side = 1, outer = T, line = 1)

# dev.off()
