# boxplots

d <- read.csv("data/processed/ocads_clean_o2.csv")
d$yr <- substr(d$DATE,1,4)

# get lsw centre
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

# compute sigma2
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)
d$sigma0 <- swSigma0(d$CTDSAL,d$theta,d$CTDPRS)

#get water masses
surf <- d[d$CTDPRS > 10 & d$CTDPRS < 200,]
lsw_int <- d[d$CTDPRS > 200 & d$CTDPRS < 2000,]
neadw <- d[d$sigma2 > 36.965 & d$sigma2 < 37.015,]
dsow <- d[d$CTDPRS > 3480,]

# # Zou et al 2024
# surf <- d[d$sigma0 > 27 & d$sigma0 < 27.69 & d$CTDSAL < 34.9,]
# lsw_int <- d[d$sigma0 > 27.7 & d$sigma0 < 27.8 & d$CTDSAL < 34.9,]
# neadw <- d[d$sigma0 > 27.81 & d$sigma0 < 27.89,]
# dsow <- d[d$sigma0 > 27.89,]
# 

# 
# boxplot(CFC12 ~ yr, 
#         data = subset(neadw, yr >= 2012 & yr <= 2026), 
#         main = "NEADW (pmol kg-1)")
# stripchart(CFC12 ~ yr, 
#            data = subset(neadw, yr >= 2012 & yr <= 2026),
#            # data = neadw,
#            vertical = TRUE, method = "jitter", add = TRUE, pch = 16)

# water masses
water_masses <- list(
  "LSW_Upper" = surf,
  "LSW_intermediate" = lsw_int,
  "NEADW" = neadw,
  "DSOW" = dsow
)
par(mfrow = c(2,2), mar = c(2, 4, 4, 2) +0.1)
for (wm in names(water_masses)) {
  
  x <- subset(water_masses[[wm]], yr >= 1992 & yr <= 2026)
  
  x$yr <- factor(x$yr, levels = 1992:2026)
  
  boxplot(OXYGEN ~ yr,
          data = x,
          main = paste(wm, "(umol kg-1)"))
  
  stripchart(OXYGEN ~ yr,
             data = x,
             vertical = TRUE,
             method = "jitter",
             add = TRUE,
             pch = 16)
}

par(mfrow = c(1, 1))
