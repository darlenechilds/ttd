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
  return(d)}

d <- read.csv("data/processed/ocads_clean_sf6.csv",header =  T, stringsAsFactors = F)   #read in data
head(d)  

d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

plot(d$LONGITUDE,d$LATITUDE)
plot(d$CTDSAL,d$CTDTMP)


long1 <- -55.5448
lat1 <- 53.6805
d$dist <- earthDist(long1,lat1,d$eventLongitude,d$eventLatitude)

range(d$dist)

fit <- Tps(x = cbind(d$dist, d$PrDM), Y = d$sf6_fmolperkg)
grid <- expand.grid(dist = seq(0,950, by = 10), p = seq(0, 3800, by = 5))
grid$sf6_map <- predict(fit, cbind(grid$dist,grid$p))
sf6.matrix <- matrix(grid$sf6_map,nrow = length(unique(grid$dist)),ncol = length(unique(grid$p)))

#find btm
# d1 <- d[,c("event","PrDM","dist")]
# btm <- aggregate(PrDM ~ event, data = d1, max, na.rm = TRUE)
# dist <- unique(d1$dist)
# btm <- cbind.data.frame(btm,dist)
# btm <- btm[order(btm$dist),]
# btm$PrDM <- btm$PrDM+20
# top <- list(4,155,0)
# btm <- rbind(top,btm)
# bt <- data.frame(event = c(99,99,99,99),PrDM = c(221.143,3800,3800,145.274),dist = c(960,960,0,0))
# btm <- rbind(btm,bt)
# write.csv(btm,"data/btm2026.csv")

btm <- read.csv("data/btm2026.csv",header =  T, stringsAsFactors = F)
btmx <- btm$dist
btmy <- btm$PrDM


# Generates 126 levels spaced logarithmically between 0.01 and 6
levs <- exp(seq(log(0.01), log(6), length.out = 50))

# Zero out anything below your minimum threshold so it doesn't break the plot
levs[1] <- 0 

library(cmocean)
my_colors <- cmocean("deep", alpha = 0.75)(100)

image.plot(
  x = unique(grid$dist),
  y = unique(grid$p),
  z = sf6.matrix,
  # ylim = rev(range(unique(grid$p))),
  ylim = rev(c(0,3700)),
  levels = levs,
  # col = mako(125, alpha = 0.5),
  col = my_colors,
  ylab = "Pressure (dbar)",
  xlab = "Distance (km)"
)


contour(
  x = unique(grid$dist),
  y = unique(grid$p),
  z = sf6.matrix,
  levels = levs,
  add = TRUE,
  drawlabels = FALSE,
  col = "black",
  lwd = 0.6
)

points(d$dist,d$PrDM, pch = 3, cex = 0.1, col = "black")
 polygon(btmx,btmy,col = "grey")
text(150,3500,paste("2026","sf6 (fmol kg-1)"))

