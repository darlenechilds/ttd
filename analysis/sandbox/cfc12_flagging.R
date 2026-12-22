# looking at cfc12 early years...
library(oce)
d <- read.csv("data/processed/ocads_clean_f12.csv")
d$yr <- as.numeric(substr(d$DATE, 1, 4))
d$theta <- swTheta(d$CTDSAL, d$CTDTMP, d$CTDPRS)
d$rho <- swRho(d$CTDSAL, d$theta, d$CTDPRS)

# Get central Labrador Sea
d <- d[d$LATITUDE > 56 &  d$LATITUDE < 60 & d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]

# d <- d[d$yr<1999,]

uyr <- unique(d$yr)

#look at stations for each year
yr <- 1995
y <- d[d$yr==yr,]
ustn <- unique(y$STNNBR)
for (i in ustn){
  f <- y[y$STNNBR==i,]
  par(mfrow = c(1,3))
  plot(f$CFC12,-f$CTDPRS, xlim = c(0,4), pch = 16, main = i)
  plot(f$CTDTMP,-f$CTDPRS, xlim = c(1,7), pch = 16)
  plot(f$CTDSAL, -f$CTDPRS, xlim = c(34.15,34.93), pch = 16)
}



# find flags
stn <- 33
w <- s[s$STNNBR==stn,]
w <- w[,c("STNNBR","SAMPNO","CTDPRS","CFC12")]
w

stn_good <- c(42,40, 38,36,35,31,30)
s_good <- s[s$STNNBR %in% stn_good,]
plot(s$CFC12,-s$CTDPRS)
points(s_good$CFC12,-s_good$CTDPRS, pch = 16, col = "blue")



cols <- rainbow(length(uyr))
plot(NA, xlim = c(0, 4), ylim = c(-4000, 0), xlab = "Tracer",   ylab = "Pressure (dbar)")
for (i in seq_along(uyr)) {
  e <- s[s$yr == uyr[i], ]
  # e <- d[d$yr == uyr[i], ]
  points(e$tracer, -e$pressure, col = cols[i], pch = 16)
  # points(e$CFC12, -e$CTDPRS, col = cols[i], pch = 16)
}
legend("bottomright", legend = uyr, col = cols, pch = 16, title = "Year")















