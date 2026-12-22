##  look at O2 with and without outliers removed

d <- read.csv("data/processed/ocads_clean_o2_woutliers.csv")
d_clean <- read.csv("data/processed/ocads_clean_o2.csv")

# Get central Labrador Sea
d <- d[d$LATITUDE > 56 &  d$LATITUDE < 60 & d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
d_clean <- d_clean[d_clean$LATITUDE > 56 &  d_clean$LATITUDE < 60 & d_clean$LONGITUDE > -54.5 & d_clean$LONGITUDE < -45,]


par(mfrow = c(1,2))
plot(d$OXYGEN,-d$CTDPRS, xlim = c(170,440) )
plot(d_clean$OXYGEN,-d_clean$CTDPRS, xlim = c(170,440) )


