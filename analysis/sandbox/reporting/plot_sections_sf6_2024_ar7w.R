rm(list = ls())

source("R/get_ar7wline.r")
source("R/earth_dist.r")

library(oce)
library(akima)
library(fields)
library(viridis)


d <- read.csv("data/processed/ocads_clean_sf6.csv",header =  T, stringsAsFactors = F)   #read in data
d$yr <- substr(d$DATE,1,4)
btm <- read.csv("data/btm2026.csv")

d <- d[d$yr==2024,]

# get stations on AR7W
d <- get_ar7w(d)

# compute distance
long1 <- min(d$LONGITUDE)
lat1 <- min(d$LATITUDE)
d$dist <- earth_dist(long1, lat1, d$LONGITUDE, d$LATITUDE)
# range(d$dist)

uyr <- sort(unique(d$yr))

# Save to a single PNG 
# png("output/sf6_obs_panel.png")#, width = 1800, height = 1800, res = 200)
# layout(matrix(c(1, 2, 2, 3), nrow = 2, byrow = TRUE),  heights = c(2, 1),
#        widths = c(1, 1))

# par(mfrow = c(4, 3))
# par(cex = 0.6, mar = c(2, 2, 2, 1), oma = c(4, 4, 4, 2), tcl = -0.25, mgp = c(2, 0.6, 0))

# yr <- uyr[11]

  e <- d
  fit <- Tps(x = cbind(e$dist, e$CTDPRS), Y = e$SF6)
  grid <- expand.grid(dist = seq(0,950, by = 10), p = seq(0, 3800, by = 5))
  grid$sf6_map <- predict(fit, cbind(grid$dist,grid$p))
  sf6.matrix <- matrix(grid$sf6_map,nrow = length(unique(grid$dist)),ncol = length(unique(grid$p)))

  oce::imagep(
  x = seq(0, 950, by = 10),
  y = seq(0, 3800, by = 5),
  z = sf6.matrix,
  ylim = c(3800, 0),
  zlim = c(0,5),
  # xlab = "Distance (km)",
  # ylab = "Pressure (dbar)",
  xlab = "",
  ylab = "",
  # mtext("SF6 Measurements (fmol kg-1)", side = 3, outer = TRUE, line = 1.5, cex = 1.2)
  
  col = oceColorsVorticity(100),
  drawPalette = T
)
 
  contour(
    x = unique(grid$dist),
    y = unique(grid$p),
    z = sf6.matrix,
    add = TRUE,
    col = "grey30",
    lwd = 0.6,
    lty = 1
  )
  # points(e$dist, e$CTDPRS, pch = 16, cex = 0.3, col = "black")
  polygon(btm$dist,btm$PrDM,col = "grey")

# text(100,3200, "AR7W")
# text(100,3500, "SF6 (fmol kg-1)")
# dev.off()

