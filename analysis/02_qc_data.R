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


d <- read.csv("data/processed/ocads_clean_f12.csv")
d$yr <- substr(d$DATE,1,4)
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)

# plot(d$CFC12,-d$CTDPRS)
# plot_conc(d,tracer = "CFC12")

#look at yearly labsea, 2022, 2023 needed attention... calibration error
d_yr <- d[d$yr==2023,]
d_yr <- d_yr[d_yr$LATITUDE>50,]
# plot(d_yr$LONGITUDE,d_yr$LATITUDE)
# write.csv(d_yr,"E:/A_docs/2022/2022_labsea_AZOMP/DATA/2022_AT4805/2022_AT4805/fr_ocads.csv" )
# write.csv(d_yr,"E:/A_docs/2023/2023_LabSea/2023_car2023537/fr_ocads.csv" )
# 


# look at lsw centre - found while plotting gamma...suspect bad meas. in 2018
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
 plot(d$LONGITUDE,d$LATITUDE)
# plot(d$CFC12,-d$CTDPRS)
# d <- d[d$CTDPRS > 10 & d$CTDPRS < 200,]  
d$yr <- substr(d$DATE,1,4)
uyear <- as.numeric(unique(d$yr))

# look at neadw
neadw <- d[which(d$LATITUDE > 56 & d$LATITUDE <60),]
neadw <- neadw[which(neadw$sigma2 > 36.965 & neadw$sigma2 < 37.015),]
# plot(neadw$CFC12,-neadw$CTDPRS)
# neadw_yr <- neadw[neadw$yr==2026,]
# points(neadw_yr$CFC12,-neadw_yr$CTDPRS, col = "blue", pch = 16)


s <- NULL
for (i in uyear[14:26]){
  neadw_yr <- neadw[neadw$yr==i,]
n_med <- median(neadw_yr$CFC12)
n_mean <- mean(neadw_yr$CFC12)
n_sd <- sd(neadw_yr$CFC12)
n_n <- nrow(neadw_yr)
a <- c(i, n_med, n_mean, n_sd, n_n)
s <- rbind(s, a)
}
s

# boxplot(CFC12 ~ yr, data = neadw)

boxplot(CFC12 ~ yr, 
        data = subset(neadw, yr >= 2012 & yr <= 2026), 
        main = "NEADW (pmol kg-1)")

stripchart(CFC12 ~ yr, 
           data = subset(neadw, yr >= 2012 & yr <= 2026),
           # data = neadw,
           vertical = TRUE,
           method = "jitter",
           add = TRUE,
           pch = 16)



i <- uyear[22]
for (i in uyear[23:25]){
  e <- d[d$yr==i,]
  plot(e$CFC12,-e$CTDPRS, pch = 16, main = i, xlim = c(0,4))
  
}

#look at recent 10 years...
drec <- d[d$yr>2017,]
plot(drec$CFC12,-drec$CTDPRS, pch = 16)

d_yr <- drec[drec$yr == "2025", ]

points(d_yr$CFC12, -d_yr$CTDPRS,
       col = "red",
       pch = 16)

# look at profiles within years
ustn <- unique(e$CASTNO)
j <- ustn[8]
for (j in ustn){
  f <- e[e$CASTNO==j,]
  plot(f$CFC12,-f$CTDPRS,pch = 16, main = j, xlim = c(0,4))
}



#  sf6 ###################################################################
source("R/plot_conc.r")
source("R/deep_conv_yrs.r")

d <- read.csv("data/processed/ocads_clean_sf6.csv")
d$yr <- substr(d$DATE,1,4)
uyear <- as.numeric(unique(d$yr))
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)
plot_conc(d,tracer = "SF6")

unique(d$EXPOCODE)
plot(d$SF6,-d$CTDPRS)

# look at lsw centre - found while plotting gamma...suspect bad meas. in 2018
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
plot(d$LONGITUDE,d$LATITUDE)
plot(d$SF6,-d$CTDPRS)
# d <- d[d$CTDPRS > 10 & d$CTDPRS < 200,]  

d$yr <- substr(d$DATE,1,4)
uyear <- as.numeric(unique(d$yr))



# look at neadw
neadw <- d[which(d$LATITUDE > 56 & d$LATITUDE <60),]
neadw <- neadw[which(neadw$sigma2 > 36.965 & neadw$sigma2 < 37.015),]

plot(neadw$SF6,-neadw$CTDPRS)
plot(neadw$LONGITUDE,neadw$LATITUDE)

i <- uyear[6]
for (i in uyear){
  e <- neadw[neadw$yr==i,]
  plot(e$SF6,-e$CTDPRS, pch = 16, main = i, xlim = c(0,4), ylim = c(-3500,-1800))
  
}

s <- NULL
for (i in uyear){
  neadw_yr <- neadw[neadw$yr==i,]
  n_med <- median(neadw_yr$SF6)
  n_mean <- mean(neadw_yr$SF6)
  n_sd <- sd(neadw_yr$SF6)
  n_n <- nrow(neadw_yr)
  a <- c(i, n_med, n_mean, n_sd, n_n)
  s <- rbind(s, a)
}
s

boxplot(SF6 ~ yr, data = neadw)

stripchart(SF6 ~ yr, data = neadw,
           vertical = TRUE,
           method = "jitter",
           add = TRUE,
           pch = 16)


i <- uyear[6]
for (i in uyear){
  e <- d[d$yr==i,]
  plot(e$SF6,-e$CTDPRS, pch = 16, main = i, xlim = c(0,4))
  
}

# 2018
ustn <- unique(e$STNNBR)
j <- ustn[7]
for (j in ustn){
  f <- e[e$STNNBR==j,]
  plot(f$SF6,-f$CTDPRS,pch = 16, main = j, xlim = c(0,4))
}

#  o2 ###################################################################
d <- read.csv("data/processed/ocads_clean_o2.csv")
source("R/plot_conc.r")
source("R/deep_conv_yrs.r")
plot(d$OXYGEN,-d$CTDPRS)
plot_conc(d,"OXYGEN")


d$yr <- substr(d$DATE,1,4)
# look at lsw centre
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
plot(d$LONGITUDE,d$LATITUDE)
uyear <- as.numeric(unique(d$yr))
i <- uyear[11]
for (i in uyear){
  e <- d[d$yr==i,]
  plot(e$OXYGEN,-e$CTDPRS, pch = 16, main = i, xlim = c(170,450))
  
}

# stns within yr
ustn <- unique(e$STNNBR)
j <- ustn[9]
for (j in ustn){
  f <- e[e$STNNBR==j,]
  plot(f$OXYGEN,-f$CTDPRS,pch = 16, main = j, xlim = c(170,450), ylim = c(-3600, 0))
}
