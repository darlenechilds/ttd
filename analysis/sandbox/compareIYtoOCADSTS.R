

# need to compare ocads ts to igors...  conclucsion better to use IY digitized data... 

library(gsw)

es <- read.csv("archive/data/raw/sal_Fig8_Yashayaev2023.csv",stringsAsFactors = F)
et <- read.csv("archive/data/raw/CT_Fig8_Yashayaev2023.csv",stringsAsFactors = F)
es$yr <- floor(es$x)
et$yr <- floor(et$x)
e <- merge(et,es,by = "yr")  # dropping some data... may have to revisit
e <- cbind.data.frame(e$yr,e$y.x,e$y.y)
colnames(e) <- c("yr","t","s")
head(e)


d <- read.csv("data/processed/ocads_clean_f12.csv")
d$yr <- substr(d$DATE,1,4)
d$sa <- gsw_SA_from_SP(d$CTDSAL,d$CTDPRS,d$LONGITUDE,d$LATITUDE)
d$ct <- gsw_CT_from_t(d$sa,d$CTDTMP,d$CTDPRS)

d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
ocads_mean_ct <- aggregate(ct ~ yr, data = d, FUN = mean)
ocads_mean_sa <- aggregate(CTDSAL ~ yr, data = d, FUN = mean)

plot(e$yr,e$t, type = "b")
points(ocads_mean_ct$yr,ocads_mean_ct$ct, col = "red", type = "b")

plot(e$yr,e$s, type = "b")
points(ocads_mean_sa$yr,ocads_mean_sa$CTDSAL, col = "red")
