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

# Choose tracer
tracer <- "CFC12"       # "CFC12" or "SF6" 

# Load tracer data
if (tracer == "CFC12") {
  
  d <- read.csv("data/processed/ocads_clean_f12.csv")
  tracer_col <- "CFC12"
  
} else if (tracer == "SF6") {
  
  d <- read.csv("data/processed/ocads_clean_sf6.csv")
  tracer_col <- "SF6"
  
}


# year
d$yr <- as.numeric(substr(d$DATE, 1, 4))


# Calculate theta and density
d$theta <- swTheta(d$CTDSAL, d$CTDTMP, d$CTDPRS)
d$rho <- swRho(d$CTDSAL, d$theta, d$CTDPRS)


# Get central Labrador Sea
d <- d[d$LATITUDE > 56 &  d$LATITUDE < 60 &
    d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

# Interpolate tracer onto standard grid

uyr <- unique(d$yr)

s <- NULL

for (i in uyr) {
  e <- d[d$yr == i, ]

  # define grid
  grid <- expand.grid(
    lat = seq(56.1, 60, by = 0.05),
    depth = seq(0, 3600, by = 5)
  )
  
  
  # interpolate tracer
  fit <- Tps(
    x = cbind(e$LATITUDE, e$CTDPRS),
    Y = e[[tracer_col]]
  )
  
  grid$map <- predict(
    fit,
    cbind(grid$lat, grid$depth)
  )
  
  
  # convert to matrix
  z.matrix <- matrix(
    grid$map,
    nrow = length(unique(grid$lat)),
    ncol = length(unique(grid$depth))
  )
  
  
  # compute mean profile
  tracer_mean <- colMeans(
    z.matrix,
    na.rm = TRUE
  )
  
  
  # make output data frame
  f <- data.frame(
    yr = i,
    pressure = unique(grid$depth),
    tracer = tracer_mean
  )
  
  
  s <- rbind(s, f)
}


# Make matrix for plotting

tracer.matrix <- matrix(
  s$tracer,
  nrow = length(unique(s$yr)),
  ncol = length(unique(s$pressure)),
  byrow = TRUE
)

# Plot

# image(
#   x = unique(s$yr),
#   y = unique(s$pressure),
#   z = tracer.matrix,
#   xlab = "Year",
#   ylab = "Pressure (dbar)",
#   main = tracer,
#   ylim = rev(range(s$pressure))
# )


cols <- colorRampPalette(
  c("blue", "white", "red")
)(25)

if (tracer == "CFC12") {
  units <- "pmol kg-1"
} else {
  units <- "fmol kg-1"
}

filled.contour(
  x = unique(s$yr),
  y = unique(s$pressure),
  z = tracer.matrix,
  col = cols,
  ylim = rev(range(s$pressure)),
  xlim = c(1990,2026),
  xlab = "Year",
  ylab = "Pressure (dbar)",
  main = paste0(tracer, " (", units, ")")
)
  