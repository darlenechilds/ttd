rm(list = ls())
library(ocedata)
library(oce)
library(akima)
library(fields)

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

path <- "E:/A_docs/2024/2024_Davis/2024_dstrait/raw_seawater_data/processed/"

d <- read.csv(paste0(path,"2024_AR8505_tracers.csv"),skip = 1, header =  T, stringsAsFactors = F,check.names = F)   #read in data

# #remove flags
fl <- read.csv(paste0(path,"flagged_data.csv"),header =  F, stringsAsFactors = F)
flag <- as.numeric(fl$V1)
ind <- which(d$id %in% flag)
d <- d[-ind,]

#re-format lat and long
lat1 <- as.numeric(substr(d$lat,19,21))
d$lat2 <- (as.numeric(substr(d$lat,21,27)))/60+lat1
long1 <- as.numeric(substr(d$long,19,22))
long2 <- (as.numeric(substr(d$long,23,28)))/60+long1
d$long2 <- -long2

#Find Lines
d$line <- substr(d$stn,15,16)
# unique(d$line)

# LS
d <- d[which(d$line=="LS"),]
# plot(d$long2,d$lat2)
lat <- max(d$lat2)
long <- min(d$long2)
d$dist <- earthDist(long,lat,d$long2,d$lat2)

# get btm
max_prdm <- tapply(d$PrDM, d$dist, max, na.rm = TRUE)
max_prdm <- data.frame(dist = names(max_prdm), max_PrDM = as.numeric(max_prdm))
max_prdm <- max_prdm[-7,]
row1 <- data.frame(dist = -20, max_PrDM = 208.2)
rowlast <- data.frame(dist = c(540, 540, -20),max_PrDM = c(54, 2600, 2600))
max_prdm <- rbind(row1, max_prdm, rowlast)

e <- d
fit <- Tps(x = cbind(e$dist, e$PrDM), Y = e$sf6_fmolperkg)
grid <- expand.grid(dist = seq(0,530, by = 10), p = seq(0, 2600, by = 5))
grid$sf6_map <- predict(fit, cbind(grid$dist,grid$p))
sf6.matrix <- matrix(grid$sf6_map,nrow = length(unique(grid$dist)),ncol = length(unique(grid$p)))

oce::imagep(
  x = seq(0, 530, by = 10),
  y = seq(0, 2600, by = 5),
  z = sf6.matrix,
  ylim = c(2600, 0),
  zlim = c(0,5),
  # xlab = "Distance (km)",
  # ylab = "Pressure (dbar)",
  xlab = "",
  ylab = "",
  # mtext("SF6 Measurements (fmol kg-1)", side = 3, outer = TRUE, line = 1.5, cex = 1.2)
  
  col = oceColorsVorticity(100),
  drawPalette = F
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
polygon(max_prdm$dist,max_prdm$max_PrDM,col = "grey")

# text(100,2300, "Labrador Sea Line")
# text(100,2500, "SF6 (fmol kg-1)")
# dev.off()


