# ==========================================================
# Script: 08_compute_AOUR.R
#
# Project:  ttd
# Purpose:  Compute apparent oxygen utilization rate AOUR = [O2sat - O2obs]/gamma
#   oxygen solubility used teh gsw package; constatns were obtained from Benson adn Krause (1984) and Barcia and Gordon (1992, 1993)
# 
# ==========================================================
library(gsw)
library(oce)
source("R/plot_conc.r")
source("R/deep_conv_yrs.r")

d <- read.csv("data/results/sf6_gamma.csv")  
s <- read.csv("data/processed/ocads_clean_o2.csv")
d <- merge(d,s, by = "SAMPNO")
d <- d[c("SAMPNO","EXPOCODE.x", "STNNBR.x", "CASTNO.x", "DATE.x", "TIME.x", "LATITUDE.x", "LONGITUDE.x", 
         "CTDPRS.x", "CTDTMP.x", "CTDSAL.x", "SALNTY.x", "SALNTY_FLAG_W.x", "SF6", "SF6_FLAG_W", 
         "yr", "Gamma", "OXYGEN",  "OXYGEN_FLAG_W")]

colnames(d) <- c("SAMPNO","EXPOCODE", "STNNBR", "CASTNO", "DATE", "TIME", "LATITUDE", "LONGITUDE", 
                 "CTDPRS", "CTDTMP", "CTDSAL", "SALNTY", "SALNTY_FLAG_W", "SF6", "SF6_FLAG_W", 
                 "yr", "Gamma", "OXYGEN",  "OXYGEN_FLAG_W")

d$sa <- gsw_SA_from_SP(d$CTDSAL,d$CTDPRS,d$LONGITUDE,d$LATITUDE)
d$pt <- gsw_pt_from_t(d$sa, d$CTDTMP, d$CTDPRS, p_ref = 0)
d$ct <- gsw_CT_from_t(d$sa,d$CTDTMP,d$CTDPRS)
d$o2_sat <- gsw_O2sol(d$sa,d$ct,d$CTDPRS,d$LONGITUDE,d$LATITUDE)
d$AOUR <- (d$o2_sat - d$OXYGEN)/d$Gamma  #umol o2 per ke per s

d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
d <- d[d$CTDPRS>2200,]

d$aour_mol02perkgpers <- d$AOUR * 10e-6 * (1/3.154e7)
ln_aour <- log(d$aour_mol02perkgpers)
oneovert <- 1/(d$pt*+273.15)
plot(oneovert,ln_aour)
plot(d$aour_mol02perkgpers,-d$CTDPRS)

cols <- colorRampPalette(c("lightblue","darkblue"))(100)
cols <- colorRampPalette(c("red","blue"))(100)
z <- cut(d$CTDPRS, 100)

plot(oneovert,
     ln_aour,
     pch = 16,
     col = cols[z])

plot(d$CTDTMP, d$aour_mol02perkgpers,
     col = cols[z],
     pch = 16,
     xlab = "Temperature (°C)",
     ylab = "AOUR")



fit <- lm(ln_aour ~ oneovert, data = d)
coef(fit)
summary(fit)



s <- d[d$yr==2018,]
s <- s[s$CTDPRS>500 & s$CTDPRS<3500,]
s$aour_mol02perkgpers <- s$AOUR * 1e-6 * (1/3.154e7)
s$ln_aour <- log(s$aour_mol02perkgpers)
s$oneovert <- 1/(s$CTDTMP+273.15)

plot(s$aour_mol02perkgpers,-s$CTDPRS)
plot(s$oneovert,s$ln_aour)

plot(s$CTDSAL,s$CTDTMP,  pch = 16)


