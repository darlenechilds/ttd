rm(list = ls())
library(oce)
library(akima)
library(fields)
library(cmocean)

# Load data
d <- read.csv("data/processed/ocads_clean_o2.csv")  
btm <- read.csv("E:/A_docs/2025/2025_labSea/reports/ventialation_labSea_2015_2025/data/btm.csv")  
d$yr <- substr(d$DATE,1,4)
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

long1 <- -55.5448
lat1 <- 53.6805
d$dist <- earthDist(long1, lat1, d$LONGITUDE, d$LATITUDE)


years <- sort(unique(d$yr))

year <- years[32]  
  d2 <- d[d$yr == year, ]

  dist <- d2$dist
  pres <- -d2$CTDPRS
  z <- as.numeric(d2$OXYGEN)
  
  fld <- with(d2, interp(x = dist, y = pres, z = z, duplicate = "strip"))
  
  
  
  image.plot(x = fld$x, y = fld$y, z = fld$z,
             xlim = c(0, 900), ylim = c(-3700, -10), zlim = c(250,325),
             xlab = "Distance (km)", ylab = "Pressure (dbar)", main = paste(as.character(year), "DO (umol kg-1)"),
             # xlab = "", ylab = "", main = as.character(year),
             legend.mar = 3, legend.width = 1.2, legend.only = FALSE,
             cex.main = 2.5, cex.lab = 2, cex.axis = 2,
             col = viridis::viridis(100, option = "D")
             
  )
  
  
  contour(x = fld$x, y = fld$y, z = fld$z,
          xlim = c(0, 900), ylim = c(-3700, 0),
          nlevels = 15, add = TRUE, drawlabels = FALSE)
  
  points(dist, -d2$CTDPRS, pch = 20, cex = 0.5, col = "black")
  polygon(btm$dist, -btm$btm_S, col = "grey")

# Global labels
mtext("Distance (km)", side = 1, outer = TRUE, line = 2.5)
mtext("Pressure (dbar)", side = 2, outer = TRUE, line = 2.5)
mtext("Dissolved Oxygen Measurements (umol kg-1)", side = 3, outer = TRUE, line = 1.5, cex = 1.2)




