rm(list = ls())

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

#get xhl
d <- d[d$LATITUDE < 46 & d$LONGITUDE < -45,]
plot(d$LONGITUDE,d$LATITUDE)

# compute distance
long1 <- min(d$LONGITUDE)
lat1 <- max(d$LATITUDE)
d$dist <- earthDist(long1, lat1, d$LONGITUDE, d$LATITUDE)
# range(d$dist)

#omit 2015 for now
d <- d[!d$yr==2015,]

uyr <- sort(unique(d$yr))

# Save to a single PNG 
# png("output/sf6_obs_panel.png")#, width = 1800, height = 1800, res = 200)

par(mfrow = c(3, 2))
par(cex = 0.6, mar = c(2, 2, 2, 1), oma = c(4, 4, 4, 2), tcl = -0.25, mgp = c(2, 0.6, 0))

# yr <- uyr[4]

for (yr in uyr) {
  e <- d[d$yr==yr,]
  
  # find btm
  max_depth <- aggregate(CTDPRS ~ dist, data = e, FUN = max, na.rm = TRUE)
  max_depth <- max_depth[!max_depth$dist %in% c(262 ,281, 306, 384, 307,339  ),]
  add_zerodist <- c(-10,149)
  max_depth <- rbind(add_zerodist,max_depth)
  
  fit <- Tps(x = cbind(e$dist, e$CTDPRS), Y = e$SF6)
  grid <- expand.grid(dist = seq(0,400, by = 5), p = seq(0, 4700, by = 20))
  grid$sf6_map <- predict(fit, cbind(grid$dist,grid$p))
  sf6.matrix <- matrix(grid$sf6_map,nrow = length(unique(grid$dist)),ncol = length(unique(grid$p)))

  oce::imagep(
  x = seq(0, 400, by = 5),
  y = seq(0, 4700, by = 20),
  z = sf6.matrix,
  ylim = c(4700, 0),
  zlim = c(0,5),
  col = oceColorsVorticity(100),
  main = yr, cex = 1, 
  drawPalette = F
)
  # points(e$dist, e$CTDPRS, pch = 16, cex = 0.3, col = "black")
  polygon(x = c(max_depth$dist, rev(max_depth$dist)), y = c(max_depth$CTDPRS, rep(5000, nrow(max_depth))),
    col = "grey40",border = NA)
}
  
mtext("Distance (km)", side = 1, outer = TRUE, line = 2.5)
mtext("Pressure (mbar)", side = 2, outer = TRUE, line = 2.5)
mtext("SF6 Measurements (fmol kg-1)", side = 3, outer = TRUE, line = 1.5, cex = 1.2)
  
# dev.off()


# ---- Shared horizontal palette underneath ---- to do