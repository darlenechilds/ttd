library(akima)
library(fields)
library(oce)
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
  return(d)}

d <- read.csv("data/processed/ocads_clean_f12.csv")
# d <- read.csv("data/processed/ocads_clean_sf6.csv")  
d <- d[d$LATITUDE < 46 & d$LONGITUDE < -45,]
d$yr <- substr(d$DATE,1,4)
# plot(d$LONGITUDE, d$LATITUDE)


d <- d[d$yr=="2018",]
long1 <- min(d$LONGITUDE)
lat1 <- max(d$LATITUDE)
d$dist <- floor(earthDist(long1,lat1,d$LONGITUDE,d$LATITUDE))


# interpolate Cant profiles in lsw centre
fit <- Tps(x = cbind(d$dist, d$CTDPRS),Y = d$CFC12)
grid <- expand.grid(dist = seq(0,400,by=5), depth = seq(0,4700,by=20))
grid$tracer_map <- predict(fit,cbind(grid$dist, grid$depth))
z.matrix <- matrix(grid$tracer_map,nrow = length(unique(grid$dist)),ncol = length(unique(grid$depth)))

# find btm
max_depth <- aggregate(CTDPRS ~ dist, data = d, FUN = max, na.rm = TRUE)
max_depth <- max_depth[!max_depth$dist %in% c(262 ,281, 306, 384, 307,339  ),]


filled.contour(
  x = unique(grid$dist),
  y = unique(grid$depth),
  z = z.matrix,
  
  zlim = c(0,4),
  ylim = rev(range(unique(grid$depth))),
  color.palette = colorRampPalette(c(
    "#00204D",
    "#2C5C85",
    "#5E8C8A",
    "#8DAA8A",
    "#C7C08A"
  )),
  
  plot.axes = {
    axis(1)
    axis(2)
    
    polygon(
      x = c(max_depth$dist, rev(max_depth$dist)),
      y = c(max_depth$CTDPRS, rep(5000, nrow(max_depth))),
      col = "grey40",
      border = NA
    )
    
    points(d$dist, d$CTDPRS, pch = 3, cex = 0.2)
  },
  
  xlab = "Distance (km)",
  ylab = "Depth (mbar)",
  main = "2018 CFC12 (pmol kg-1)"
)

