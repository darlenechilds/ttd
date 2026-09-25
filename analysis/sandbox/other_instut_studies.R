
source("R/read_ocads.r")
source("R/read_ocads_file.r")

urls
url1 <- "https://www.ncei.noaa.gov/data/oceans/ncei/ocads/data/0115005/a20_hy1.csv"
url2 <- "https://www.ncei.noaa.gov/data/oceans/ncei/ocads/data/0115005/a22_hy1.csv"
url3 <- "https://www.ncei.noaa.gov/data/oceans/ncei/ocads/data/0115005/a24_hy1.csv"


for i ing 
d <- read_ocads_file(i)

d <- d[c("EXPOCODE","STNNBR","CASTNO","SAMPNO","DATE","TIME",
         "LATITUDE","LONGITUDE","CTDPRS","CTDTMP","CTDSAL","SALNTY","SALNTY_FLAG_W",
         "CFC12","CFC12_FLAG_W")]
numeric_cols <- c("STNNBR","LATITUDE", "LONGITUDE", "CTDPRS", "CTDTMP", "CTDSAL",
                  "SALNTY",  "CFC12")
d[numeric_cols] <- lapply(d[numeric_cols], as.numeric)

d <- d[d$CFC12_FLAG_W ==2 | d$CFC12_FLAG_W==6, ]





plot(d$CFC12,-d$CTDPRS)
plot(d$LONGITUDE,d$LATITUDE)
