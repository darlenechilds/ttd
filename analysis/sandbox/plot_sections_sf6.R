# rm(list = ls())

source("R/get_ar7wline.r")

library(oce)
library(akima)
library(fields)
library(viridis)

earthDist <- function (lon1, lat1, lon2, lat2){
  rad <- pi/180
  a1 <- lat1 * rad
  a2 <- lon1 * rad
  b1 <- lat2 * rad
  b2 <- lon2 * rad
  dlon <- b2 - a2
  dlat <- b1 - a1
  a <- (sin(dlat/2))^2 + cos(a1) * cos(b1) * (sin(dlon/2))^2
  c <- 2 * atan2(sqrt(a), sqrt(1 - a))
  R <- 6378.145
  d <- R * c
  return(d)
}


d <- read.csv("data/processed/ocads_clean_sf6.csv",header =  T, stringsAsFactors = F)   #read in data
d$yr <- substr(d$DATE,1,4)
btm <- read.csv("data/btm2026.csv")

# plot(d$LONGITUDE,d$LATITUDE)

# get stations on AR7W
d <- get_ar7w(d)

#check, with coodinates from the function 
# plot(d$LONGITUDE,d$LATITUDE, xlim = c(-57,-47))
# # Draw the section line 
# lines(c(lon1, lon2), c(lat1, lat2),
#       col = "red", lwd = 2)
# # Add the endpoints (fr get_ar7w function)
# points(c(lon1, lon2), c(lat1, lat2),
#        pch = 19, col = "red")



# compute distance
long1 <- min(d$LONGITUDE)
lat1 <- min(d$LATITUDE)
d$dist <- earthDist(long1, lat1, d$LONGITUDE, d$LATITUDE)
# range(d$dist)

# plot a section/year
# d <- d[d$yr==2026,]
# cols <- oceColorsVorticity(100)
# z <- d$SF6
# zcol <- cols[cut(z, breaks = 100, labels = FALSE)]
# plot(d$dist, d$CTDPRS, pch = 21, bg = zcol, col = NA, xlim = c(0, 950), ylim = c(3800, 0),
#      xlab = "Distance (km)", ylab = "Pressure (dbar)", main = "SF6 section")

uyr <- sort(unique(d$yr))

# Save to a single PNG 
# png("output/sf6_obs_panel.png")#, width = 1800, height = 1800, res = 200)

par(mfrow = c(4, 3))
par(cex = 0.6, mar = c(2, 2, 2, 1), oma = c(4, 4, 4, 2), tcl = -0.25, mgp = c(2, 0.6, 0))

# yr <- uyr[12]

for (yr in uyr[2:13]) {
  e <- d[d$yr==yr,]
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
  col = oceColorsVorticity(100),
  main = yr, cex = 1, 
  drawPalette = F
)
  # points(e$dist, e$CTDPRS, pch = 16, cex = 0.3, col = "black")
  polygon(btm$dist,btm$PrDM,col = "grey")
}
  
mtext("Distance (km)", side = 1, outer = TRUE, line = 2.5)
mtext("Pressure (mbar)", side = 2, outer = TRUE, line = 2.5)
mtext("SF6 Measurements (fmol kg-1)", side = 3, outer = TRUE, line = 1.5, cex = 1.2)
  
# dev.off()


# ---- Shared horizontal palette underneath ---- to do