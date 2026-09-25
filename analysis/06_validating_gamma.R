# ==========================================================
# Script: 06_validating_gamma.R
#
# Project:  ttd
# Purpose:  comparing and contrasting mean ages derived from sf6 adn F12
# 
# Notes:  for now using LRs time varying % saturation model based on f12 observed saturation, 
#     This is still exploratory...  manually visualizing the data
# ==========================================================
library(oce)

d_f12 <- read.csv("data/results/f12_gamma.csv")
d <- read.csv("data/results/sf6_gamma.csv")

#get ar7w line/ centre
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

#get f12 for sf6 onwards
d <- merge(d,d_f12,by = "SAMPNO", all.x = T)
ind <- which(is.na(d$yr.y))
d <- d[-ind,]

d <- d[c("SAMPNO","EXPOCODE.x","STNNBR.x","CASTNO.x","DATE.x","TIME.x","LATITUDE.x","LONGITUDE.x",
       "CTDPRS.x","CTDTMP.x","CTDSAL.x","yr.x","Gamma.x", "Gamma.y")]
colnames(d) <- c("SAMPNO","EXPOCODE","STNNBR","CASTNO","DATE","TIME","LATITUDE","LONGITUDE",
                   "CTDPRS","CTDTMP","CTDSAL","yr","Gamma_sf6", "Gamma_cfc12")

d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)
d$sigma0 <- swSigma0(d$CTDSAL,d$theta,d$CTDPRS)


# plot(d$Gamma_cfc12,d$Gamma_sf6, ylim = c(0, 200), xlim = c(0, 200),
#      xlab = "CFC-12 Age (years)",
#      ylab = "SF6 Age (years)",
#      pch = 16)
# abline(0,1,col="red",lwd=2)
# 
# bias <- mean(d$Gamma_sf6 - d$Gamma_cfc12, na.rm = TRUE)
# rmse <- sqrt(mean((d$Gamma_sf6 - d$Gamma_cfc12)^2, na.rm = TRUE))
# r <- cor(d$Gamma_sf6,d$Gamma_cfc12,use = "complete.obs")
# 
# cat("Bias =", round(bias,2), "years\n")
# cat("RMSE =", round(rmse,2), "years\n")
# cat("Correlation =", round(r,3), "\n")
# 
# hist(d$Gamma_sf6 - d$Gamma_cfc12)
# plot(d$Gamma_sf6 - d$Gamma_cfc12, -d$CTDPRS)
# plot(d$Gamma_sf6 - d$Gamma_cfc12, d$sigma2)
# 
# # look at each year
uyear <- unique(d$yr)
# i <- uyear[10]
# s <- NULL
# for (i in uyear){
#   e <- d[d$yr==i,]
#   bias <- mean(e$Gamma_sf6 - e$Gamma_cfc12, na.rm = TRUE)
#   rmse <- sqrt(mean((e$Gamma_sf6 - e$Gamma_cfc12)^2, na.rm = TRUE))
#   r <- cor(e$Gamma_sf6,e$Gamma_cfc12,use = "complete.obs")
#   data <- c(i, bias, rmse, r)  
#   s <- rbind(s, data)
# }
# 
# s <- as.data.frame(s, row.names = F)
# names(s) <- c("year","bias","rmse","r")
# s

# look at each water mass
# get water masses
# surf <- d[d$CTDPRS.x > 10 & d$CTDPRS.x < 200,]
surf <- d[d$sigma0 > 27 & d$sigma0 < 27.69 & d$CTDSAL < 34.9,]  #zou et al., 2026
# bias <- mean(surf$Gamma_sf6 - surf$Gamma_cfc12, na.rm = TRUE)
# rmse <- sqrt(mean((surf$Gamma_sf6 - surf$Gamma_cfc12)^2, na.rm = TRUE))
# r <- cor(surf$Gamma_sf6,surf$Gamma_cfc12,use = "complete.obs")

surf_s <- NULL
for (i in uyear){
  e <- surf[surf$yr==i,]
  bias <- mean(e$Gamma_sf6 - e$Gamma_cfc12, na.rm = TRUE)
  rmse <- sqrt(mean((e$Gamma_sf6 - e$Gamma_cfc12)^2, na.rm = TRUE))
  r <- cor(e$Gamma_sf6,e$Gamma_cfc12,use = "complete.obs")
  data <- c(i, bias, rmse, r)  
  names(data) <- c("year","bias","rmse","r")
  surf_s <- as.data.frame(rbind(surf_s, data))
}

# lsw_int <- d[d$CTDPRS.x > 200 & d$CTDPRS.x < 2000,]
lsw_int <- d[d$sigma0 > 27.7 & d$sigma0 < 27.8 & d$CTDSAL < 34.9,]
lsw_int_s <- NULL
for (i in uyear){
  e <- lsw_int[lsw_int$yr==i,]
  bias <- mean(e$Gamma_sf6 - e$Gamma_cfc12, na.rm = TRUE)
  rmse <- sqrt(mean((e$Gamma_sf6 - e$Gamma_cfc12)^2, na.rm = TRUE))
  r <- cor(e$Gamma_sf6,e$Gamma_cfc12,use = "complete.obs")
  data <- c(i, bias, rmse, r)  
  names(data) <- c("year","bias","rmse","r")
  lsw_int_s <- as.data.frame(rbind(lsw_int_s, data))
}

# neadw <- d[d$sigma2 > 36.96 & d$sigma2 < 37.1,]
neadw <- d[d$sigma0 > 27.81 & d$sigma0 < 27.89,]
neadw_s <- NULL
for (i in uyear){
  e <- neadw[neadw$yr==i,]
  bias <- mean(e$Gamma_sf6 - e$Gamma_cfc12, na.rm = TRUE)
  rmse <- sqrt(mean((e$Gamma_sf6 - e$Gamma_cfc12)^2, na.rm = TRUE))
  r <- cor(e$Gamma_sf6,e$Gamma_cfc12,use = "complete.obs")
  data <- c(i, bias, rmse, r)  
  names(data) <- c("year","bias","rmse","r")
  neadw_s <- as.data.frame(rbind(neadw_s, data))
}

# dsow <- d[d$CTDPRS > 3480,]
dsow <- d[d$sigma0 > 27.89,]
dsow_s <- NULL
for (i in uyear){
  e <- dsow[dsow$yr==i,]
  bias <- mean(e$Gamma_sf6 - e$Gamma_cfc12, na.rm = TRUE)
  rmse <- sqrt(mean((e$Gamma_sf6 - e$Gamma_cfc12)^2, na.rm = TRUE))
  r <- cor(e$Gamma_sf6,e$Gamma_cfc12,use = "complete.obs")
  data <- c(i, bias, rmse, r)  
  names(data) <- c("year","bias","rmse","r")
  dsow_s <- as.data.frame(rbind(dsow_s, data))
}

  
par(mfrow = c(2,1), mar = c(3, 4, 2, 1) + 0.1)

plot(surf_s$year,surf_s$bias, pch = 16, ylim = c(-40, 50), type = "b", ylab = "Abs. diff. (years)")
points(lsw_int_s$year,lsw_int_s$bias,  col = "black", pch = 15, type = "b")
points(neadw_s$year,neadw_s$bias, col = "black", pch = 17, type = "b")
points(dsow_s$year,dsow_s$bias, col = "black", pch = 4, type = "b")

plot(surf_s$year,surf_s$rmse, pch = 16, ylim = c(-30, 70), type = "b", ylab = "rmse")
points(lsw_int_s$year,lsw_int_s$rmse,  col = "black", pch = 15, type = "b")
points(neadw_s$year,neadw_s$rmse, col = "black", pch = 17, type = "b")
points(dsow_s$year,dsow_s$rmse, col = "black", pch = 4, type = "b")

legend("topleft",
       legend = c("LSW_Upper", "LSW_intermediate", "NEADW", "DSOW"),
       # col = c("black", "blue", "darkgreen", "darkred"),
       pch = c(16, 15, 17, 4), 
       bty = "n",cex = 0.7)
