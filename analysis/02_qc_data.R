# ==========================================================
# Script: 02_qc_data.R
#
# Project:  ttd
# Purpose: double check ocads flags/qc data that has not been 
#   flagged by ocads yet. 
# manual process to id outliers, zeros, etc and flag IDs in
# cleaning scripts 
# ==========================================================
library(oce)
source("R/plot_conc.r")
source("R/deep_conv_yrs.r")
source("R/sf6_solubility.r")
source("R/f12_solubility.r")
# d <- read.csv("data/processed/ocads_clean_f12.csv")
d <- read.csv("data/processed/ocads_clean_sf6.csv")

# atm <- read.csv("data/processed/noaa_f12_atm.csv")
atm <- read.csv("data/processed/noaa_sf6_atm.csv")

atm$yr <- floor(atm$YEAR)

# atm <- aggregate(CFC12 ~ yr, data = atm, FUN = mean)
atm <- aggregate(SF6 ~ yr, data = atm, FUN = mean)


d$yr <- substr(d$DATE,1,4)
 
# plot(d$CFC12,-d$CTDPRS)
# plot_conc(d,tracer = "CFC12")
plot_conc(d,tracer = "SF6")


d$SA <- gsw_SA_from_SP(d$CTDSAL, d$CTDPRS, d$LONGITUDE, d$LATITUDE)
d$CT <- gsw_CT_from_t(d$SA, d$CTDTMP, d$CTDPRS)
d$pt <- gsw_pt_from_CT(d$SA, d$CTDTMP)
d$sigma2 <- gsw_sigma2(d$SA,d$CT)


# look at saturation
yrs <- sort(unique(d$yr))
# y <- "2026"
sat <- lapply(yrs, function(y) {
  
  # atmospheric CFC-12 for this year
  # atm_y <- (atm$CFC12[atm$yr == y])/1e12  #  atm
  atm_y <- (atm$SF6[atm$yr == y])/1e12  #  atm
  
  # seawater observations for this year
  x <- d[d$yr == y, ]
  
  # calculate saturation
  # f12_f <- f12_solubility(x$CTDTMP,x$CTDSAL)  #mol kg-1 atm-1
  # f12_C_star <- f12_f*atm_y*1e12  #pmol kg-1
  # x$sat <- x$CFC12/f12_C_star*100  #% 
  # 
  sf6_f <- sf6_solubility(x$CT,x$SA)  #mol kg-1 atm-1
  sf6_C_star <- sf6_f*atm_y*1e15  #fmol kg-1
  x$sat <- x$SF6/sf6_C_star*100  #% 
  
  
  x
  
})

sat <- do.call(rbind, sat)

d <- sat
# look at lsw centre 
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
# d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
# plot(d$LONGITUDE,d$LATITUDE)
plot(d$sat,-d$CTDPRS)

s <- d[d$yr==2026,]
plot(d$sat,-d$CTDPRS)
points(s$sat,-s$CTDPRS, pch = 16, col = "blue")


par(mfrow = c(3, 3),
    mar = c(3, 3, 2, 1))

# Plot saturation for each year
for (yr in yrs[5:13]) {
  
  s <- d[d$yr == yr, ]
  
  plot(s$sat, -s$CTDPRS,
       pch = 16,
       col = "blue",
       xlab = "SF6 saturation (%)",
       ylab = "Depth (dbar)",
       xlim = c(0, 120),
       ylim = c(-4000, 0),
       main = yr)
}






# # Zou et al 2024
surf <- d[d$sigma0 > 27 & d$sigma0 < 27.69 & d$CTDSAL < 34.9,]
lsw_int <- d[d$sigma0 > 27.7 & d$sigma0 < 27.8 & d$CTDSAL < 34.9,]
neadw <- d[d$sigma0 > 27.81 & d$sigma0 < 27.89,]
dsow <- d[d$sigma0 > 27.89,]

#means for each water mass for each year
# surf_ave <- aggregate(SF6 ~ yr, data = surf, FUN = mean)
surf_ave <- aggregate(reformulate("yr", response = tracer), data = surf, FUN = mean)
lsw_int_ave <- aggregate(reformulate("yr", response = tracer), data = lsw_int, FUN = mean)
neadw_ave <- aggregate(reformulate("yr", response = tracer), data = neadw, FUN = mean)
dsow_ave <- aggregate(reformulate("yr", response = tracer), data = dsow, FUN = mean)


#plot each water mass

plot(surf_ave$yr,surf_ave[[tracer]], ylim = ylim, xlim = c(1992,2026), pch = 16, type = "b", xlab = "Year", ylab = ylab)
deep_conv_yrs()

points(lsw_int_ave$yr,lsw_int_ave[[tracer]], col = "black", pch = 15, type = "b")
points(neadw_ave$yr,neadw_ave[[tracer]], col = "black", pch = 17, type = "b")
points(dsow_ave$yr,dsow_ave[[tracer]], col = "black", pch = 4, type = "b")

legend("topleft",
         legend = c("LSW_Upper", "LSW_intermediate", "NEADW", "DSOW"),
         # col = c("black", "blue", "darkgreen", "darkred"),
         pch = c(16, 15, 17, 4), 
         bty = "n",cex = 0.9)



# # d <- d[d$CTDPRS > 10 & d$CTDPRS < 200,]  
# d$yr <- substr(d$DATE,1,4)
# uyear <- as.numeric(unique(d$yr))
# 
# # look at neadw
# neadw <- d[which(d$LATITUDE > 56 & d$LATITUDE <60),]
# neadw <- neadw[which(neadw$sigma2 > 36.965 & neadw$sigma2 < 37.015),]
# # plot(neadw$CFC12,-neadw$CTDPRS)
# # neadw_yr <- neadw[neadw$yr==2026,]
# # points(neadw_yr$CFC12,-neadw_yr$CTDPRS, col = "blue", pch = 16)
# 
# 
# s <- NULL
# for (i in uyear[14:26]){
#   neadw_yr <- neadw[neadw$yr==i,]
# n_med <- median(neadw_yr$CFC12)
# n_mean <- mean(neadw_yr$CFC12)
# n_sd <- sd(neadw_yr$CFC12)
# n_n <- nrow(neadw_yr)
# a <- c(i, n_med, n_mean, n_sd, n_n)
# s <- rbind(s, a)
# }
# s
# 
# # boxplot(CFC12 ~ yr, data = neadw)
# 
# boxplot(CFC12 ~ yr, 
#         data = subset(neadw, yr >= 2012 & yr <= 2026), 
#         main = "NEADW (pmol kg-1)")
# 
# stripchart(CFC12 ~ yr, 
#            data = subset(neadw, yr >= 2012 & yr <= 2026),
#            # data = neadw,
#            vertical = TRUE,
#            method = "jitter",
#            add = TRUE,
#            pch = 16)
# 
# 
# 
# i <- uyear[22]
# for (i in uyear[23:25]){
#   e <- d[d$yr==i,]
#   plot(e$CFC12,-e$CTDPRS, pch = 16, main = i, xlim = c(0,4))
#   
# }
# 
# #look at recent 10 years...
# drec <- d[d$yr>2017,]
# plot(drec$CFC12,-drec$CTDPRS, pch = 16)
# 
# d_yr <- drec[drec$yr == "2025", ]
# 
# points(d_yr$CFC12, -d_yr$CTDPRS,
#        col = "red",
#        pch = 16)
# 
# # look at profiles within years
# ustn <- unique(e$CASTNO)
# j <- ustn[8]
# for (j in ustn){
#   f <- e[e$CASTNO==j,]
#   plot(f$CFC12,-f$CTDPRS,pch = 16, main = j, xlim = c(0,4))
# }
# 
# 
# 
# #  sf6 ###################################################################
# source("R/plot_conc.r")
# source("R/deep_conv_yrs.r")
# 
# d <- read.csv("data/processed/ocads_clean_sf6.csv")
# d$yr <- substr(d$DATE,1,4)
# plot_conc(d,tracer = "SF6")

# unique(d$EXPOCODE)
# plot(d$SF6,-d$CTDPRS)
# 
# # look at lsw centre - found while plotting gamma...suspect bad meas. in 2018
# d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
# d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
# plot(d$LONGITUDE,d$LATITUDE)
# plot(d$SF6,-d$CTDPRS)
# # d <- d[d$CTDPRS > 10 & d$CTDPRS < 200,]  
# 
# d$yr <- substr(d$DATE,1,4)
# uyear <- as.numeric(unique(d$yr))
# 
# 
# 
# # look at neadw
# neadw <- d[which(d$LATITUDE > 56 & d$LATITUDE <60),]
# neadw <- neadw[which(neadw$sigma2 > 36.965 & neadw$sigma2 < 37.015),]
# 
# plot(neadw$SF6,-neadw$CTDPRS)
# plot(neadw$LONGITUDE,neadw$LATITUDE)
# 
# i <- uyear[6]
# for (i in uyear){
#   e <- neadw[neadw$yr==i,]
#   plot(e$SF6,-e$CTDPRS, pch = 16, main = i, xlim = c(0,4), ylim = c(-3500,-1800))
#   
# }
# 
# s <- NULL
# for (i in uyear){
#   neadw_yr <- neadw[neadw$yr==i,]
#   n_med <- median(neadw_yr$SF6)
#   n_mean <- mean(neadw_yr$SF6)
#   n_sd <- sd(neadw_yr$SF6)
#   n_n <- nrow(neadw_yr)
#   a <- c(i, n_med, n_mean, n_sd, n_n)
#   s <- rbind(s, a)
# }
# s
# 
# boxplot(SF6 ~ yr, data = neadw)
# 
# stripchart(SF6 ~ yr, data = neadw,
#            vertical = TRUE,
#            method = "jitter",
#            add = TRUE,
#            pch = 16)
# 
# 
# i <- uyear[6]
# for (i in uyear){
#   e <- d[d$yr==i,]
#   plot(e$SF6,-e$CTDPRS, pch = 16, main = i, xlim = c(0,4))
#   
# }
# 
# # 2018
# ustn <- unique(e$STNNBR)
# j <- ustn[7]
# for (j in ustn){
#   f <- e[e$STNNBR==j,]
#   plot(f$SF6,-f$CTDPRS,pch = 16, main = j, xlim = c(0,4))
# }
# 
# #  o2 ###################################################################
# d <- read.csv("data/processed/ocads_clean_o2.csv")
# source("R/plot_conc.r")
# source("R/deep_conv_yrs.r")
# plot(d$OXYGEN,-d$CTDPRS)
# plot_conc(d,"OXYGEN")
# 
# 
# d$yr <- substr(d$DATE,1,4)
# # look at lsw centre
# d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
# d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
# plot(d$LONGITUDE,d$LATITUDE)
# uyear <- as.numeric(unique(d$yr))
# i <- uyear[11]
# for (i in uyear){
#   e <- d[d$yr==i,]
#   plot(e$OXYGEN,-e$CTDPRS, pch = 16, main = i, xlim = c(170,450))
#   
# }
# 
# # stns within yr
# ustn <- unique(e$STNNBR)
# j <- ustn[9]
# for (j in ustn){
#   f <- e[e$STNNBR==j,]
#   plot(f$OXYGEN,-f$CTDPRS,pch = 16, main = j, xlim = c(170,450), ylim = c(-3600, 0))
# }
