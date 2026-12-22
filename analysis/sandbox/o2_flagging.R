# looking at cfc12 early years...
library(oce)
d <- read.csv("data/processed/ocads_clean_o2.csv")
d$yr <- as.numeric(substr(d$DATE, 1, 4))
d$theta <- swTheta(d$CTDSAL, d$CTDTMP, d$CTDPRS)
d$rho <- swRho(d$CTDSAL, d$theta, d$CTDPRS)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)

d <- d[order(d$yr),]

# Get central Labrador Sea
d <- d[d$LATITUDE > 56 &  d$LATITUDE < 60 & d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

uyr <- unique(d$yr)

# look at NEADW values
# dneadw <- d[d$sigma2 > 36.965 & d$sigma2 < 37.015,]
dneadw <- d[d$CTDPRS>2500 & d$CTDPRS<=3000,]

# par(mfrow = c(1, 1), mar = c(3, 4, 1, 1))

boxplot(OXYGEN ~ yr, data = dneadw, main = "NEADW (2500-3000dbar) (umol kg-1)")
stripchart(OXYGEN ~ yr, data = dneadw,
           vertical = TRUE,  method = "jitter",
           add = TRUE, pch = 16)

# plot neadw mean 02
j <- NULL
for (i in uyr){
  e <- dneadw[dneadw$yr==i,]
  neadw_mean <- mean(e$OXYGEN)
  data <- c(i,neadw_mean)
  j <- rbind(j,data)
  
}
j <- as.data.frame(j)
j <- j[order(j$V1),] 

plot(j$V1,j$V2, pch = 16, ylim = c(270,300),   main = "mean O2 NEADW (2500-3000dbar)")


# compare with glodap product
# glo <- read.csv("data/raw/GLODAPv2.2020_Atlantic_Ocean.csv")
glo <- read.csv("data/raw/GLODAPv3_Atlantic_Ocean.csv")
# glo <- read.csv("https://www.ncei.noaa.gov/data/oceans/ncei/ocads/data/0315582/GLODAPv3_Atlantic_Ocean.csv")

head(glo)
# glo_s <- glo[,c("G2cruise","year", "G2latitude", "G2longitude", "G2pressure", "G2temperature", 
                # "G2salinity", "G2oxygen")]

glo_s <- glo[,c("expocode","year", "latitude", "longitude", "pressure", "temperature",
                "salinity", "oxygen")]



#filter NEADW
ar7w_area <- glo_s[glo_s$latitude  >= 56 & glo_s$latitude <= 60 &
                     glo_s$longitude >= -54.5 & glo_s$longitude <= -45,]
ar7w_area <- ar7w_area[order(ar7w_area$year),]
neadw_glo <- ar7w_area[ar7w_area$pressure > 2500 & ar7w_area$pressure<=3000, ]

# plot(neadw_glo$G2year,neadw_glo$G2oxygen)
# points(dneadw$yr,dneadw$OXYGEN, col = "red")

neadw_glo_ave <- aggregate(G2oxygen ~ G2year, data = neadw_glo, FUN = mean)
points(neadw_glo_ave$G2year,neadw_glo_ave$G2oxygen, col = "red", pch = 16)

plot(neadw_glo_ave$G2year,neadw_glo_ave$G2oxygen, ylim = c(270,300),col = "red", pch = 16)
points(j$V1,j$V2, pch = 16)

names(neadw_glo_ave) <- c("yr","o2_glo") 
names(j) <- c("yr","o2")

glo_j <- merge(neadw_glo_ave,j,by = "yr")

# plot(dneadw$sigma2,dneadw$OXYGEN)
# range(dneadw$sigma2)

# plot o2 vs density
# cols <- rainbow(length(uyr))
# plot(NA, ylim = c(265, 312), xlim = c(36.9,37.2), xlab = "sigma 2",   ylab = "o2 (umol kg-1)")
# for (i in seq_along(uyr)) {
#    e <- dneadw[dneadw$yr == uyr[i], ]
#    points(e$sigma2, e$OXYGEN, col = cols[i], pch = 16)
# }
# legend("bottomright", legend = uyr, col = cols, pch = 19, title = "Year")

# look at a common density interval

par(mfrow = c(2, 1), mar = c(3, 4, 1, 1))

neadw2 <- dneadw[dneadw$sigma2 >= 37.00 & dneadw$sigma2 <= 37.08, ]

o2_mean <- numeric(length(uyr))
for (i in seq_along(uyr)) {
  e <- neadw2[neadw2$yr == uyr[i], ]
  o2_mean[i] <- mean(e$OXYGEN, na.rm = TRUE)
}
plot(uyr, o2_mean, pch = 16, xlab = "Year", ylab = "Oxygen (umol kg-1)",
     main = "Mean NEADW oxygen: density range 37.00-37.08")

# look at mean density for each hear 

mean_sig2 <- numeric(length(uyr))
for (i in seq_along(uyr)) {
  e <- dneadw[dneadw$yr == uyr[i], ]
  mean_sig2[i] <- mean(e$sigma2, na.rm = TRUE)
}
plot(uyr, mean_sig2, pch = 16,   xlab = "Year",  ylab = "Mean sigma 2",
     main = "Mean NEADW (2500-3000dbar) density")


# look at residules
fit <- lm(OXYGEN ~ sigma2, data = dneadw)
dneadw$resid <- residuals(fit)

res_mean <- numeric(length(uyr))
for (i in seq_along(uyr)) {
  e <- dneadw[dneadw$yr == uyr[i], ]
  res_mean[i] <- mean(e$resid, na.rm = TRUE)
}

plot(uyr, res_mean,  pch = 16, xlab = "Year", ylab = "Oxygen residual (umol kg-1)",
     main = "NEADW oxygen residuals")
abline(h = 0, lty = 2)













# yr <- 1992
# yneadw <- dneadw[dneadw$yr==yr,]
# yneadw <- yneadw[,c("STNNBR","SAMPNO","CTDPRS","OXYGEN")]
# par(mfrow = c(1,1))
# plot(yneadw$OXYGEN,-yneadw$CTDPRS)

# plot(dneadw$OXYGEN,-dneadw$CTDPRS)


# # Profiles
# # look at stations for each year
# yr <- 2025
# y <- d[d$yr==yr,]
# y <- y[,c("STNNBR","SAMPNO","CTDPRS","OXYGEN")]
# par(mfrow = c(1,1))
# plot(y$OXYGEN,-y$CTDPRS)
# 
# ustn <- unique(y$STNNBR)
# for (i in ustn){
#   f <- y[y$STNNBR==i,]
#   par(mfrow = c(1,3))
#   plot(f$OXYGEN,-f$CTDPRS, xlim = range(y$OXYGEN), pch = 16, main = i)
#   plot(f$CTDTMP,-f$CTDPRS, xlim = c(1,7), pch = 16)
#   plot(f$CTDSAL, -f$CTDPRS, xlim = c(34.15,34.93), pch = 16)
# }
# 
# # find flags
# stn <- 14
# w <- y[y$STNNBR==stn,]
# w <- w[,c("STNNBR","SAMPNO","CTDPRS","OXYGEN")]
# w
# 
# 
# 
# d1993 <- d[d$yr==1993,]
# d1993$OXYGEN <- d1993$OXYGEN+5
# d <- d[!d$yr==1993,]
# d <- rbind(d1993,d)
# 
# cols <- rainbow(length(uyr[1:5]))
# plot(NA, xlim = c(270, 312), ylim = c(-4000, 0), xlab = "Tracer",   ylab = "Pressure (dbar)")
# for (i in seq_along(uyr[1:5])) {
#   e <- s[s$yr == uyr[i], ]
#   # e <- d[d$yr == uyr[i], ]
#   points(e$tracer, -e$pressure, col = cols[i], pch = 16)
#   # points(e$OXYGEN, -e$CTDPRS, col = cols[i], pch = 16)
# }
# legend("bottomright", legend = uyr[1:5], col = cols, pch = 16, title = "Year")
#   ``
###########################################
