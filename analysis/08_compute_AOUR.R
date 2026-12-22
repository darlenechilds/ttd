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
source("R/compute_inventory_year.r")

d1 <- read.csv("data/results/sf6_gamma.csv")  
d2 <- read.csv("data/results/f12_gamma.csv")  
s <- read.csv("data/processed/ocads_clean_o2.csv")


#merge o2 and gamma sf6
d1 <- merge(d1,s, by = "SAMPNO")
d1 <- d1[c("SAMPNO","EXPOCODE.x", "STNNBR.x", "CASTNO.x", "DATE.x", "TIME.x", "LATITUDE.x", "LONGITUDE.x", 
         "CTDPRS.x", "CTDTMP.x", "CTDSAL.x", "SALNTY.x", "SALNTY_FLAG_W.x", 
         "yr", "Gamma", "OXYGEN",  "OXYGEN_FLAG_W")]

colnames(d1) <- c("SAMPNO","EXPOCODE", "STNNBR", "CASTNO", "DATE", "TIME", "LATITUDE", "LONGITUDE", 
                 "CTDPRS", "CTDTMP", "CTDSAL", "SALNTY", "SALNTY_FLAG_W", 
                 "yr", "Gamma", "OXYGEN",  "OXYGEN_FLAG_W")

# merge o2 and cfc12
d2 <- merge(d2,s,by = "SAMPNO")
d2 <- d2[c("SAMPNO","EXPOCODE.x", "STNNBR.x", "CASTNO.x", "DATE.x", "TIME.x", "LATITUDE.x", "LONGITUDE.x", 
         "CTDPRS.x", "CTDTMP.x", "CTDSAL.x", "SALNTY.x", "SALNTY_FLAG_W.x", 
         "yr", "Gamma", "OXYGEN",  "OXYGEN_FLAG_W")]
colnames(d2) <- c("SAMPNO","EXPOCODE", "STNNBR", "CASTNO", "DATE", "TIME", "LATITUDE", "LONGITUDE", 
                 "CTDPRS", "CTDTMP", "CTDSAL", "SALNTY", "SALNTY_FLAG_W", 
                 "yr", "Gamma", "OXYGEN",  "OXYGEN_FLAG_W")

d2 <- d2[d2$yr<2019,]
d1 <- d1[d1$yr>2018,]

d <- rbind(d2,d1)

#compute stuff
d$sa <- gsw_SA_from_SP(d$CTDSAL,d$CTDPRS,d$LONGITUDE,d$LATITUDE)
d$pt <- gsw_pt_from_t(d$sa, d$CTDTMP, d$CTDPRS, p_ref = 0)
d$ct <- gsw_CT_from_t(d$sa,d$CTDTMP,d$CTDPRS)
d$o2_sat <- gsw_O2sol(d$sa,d$ct,d$CTDPRS,d$LONGITUDE,d$LATITUDE)
d$AOU <- (d$o2_sat - d$OXYGEN)  #umol o2 per kg 
d$AOUR <- (d$o2_sat - d$OXYGEN)/d$Gamma  #umol o2 per kg per yr
d$theta <- swTheta(d$CTDSAL,d$CTDTMP,d$CTDPRS,referencePressure = 0)
d$sigma2 <- swSigma2(d$CTDSAL,d$theta,d$CTDPRS)
d$sigma0 <- swSigma0(d$CTDSAL,d$theta,d$CTDPRS)
d$rho <- swRho(d$CTDSAL,d$CTDTMP,d$CTDPRS)


#get centre
d <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
d <- d[d$LONGITUDE > -54.5 & d$LONGITUDE < -45,]
#remove the surface 
d <- d[d$CTDPRS>200,]

#plot water masses
# par(mfrow = c(2,1), mar = c(3, 4, 2, 1) + 0.1)
# plot_conc(d, "AOU")
# plot_conc(d, "AOUR")
# plot_conc(d, "OXYGEN")


uyr <- unique(d$yr)

aour_int <- numeric(length(uyr))

for (i in seq_along(uyr)) {
  
  aour_int[i] <- compute_inventory_year(d, uyr[i], "AOUR")
  
}

# mol o2 m-2 yr-1
O2_results <- data.frame(
  yr = uyr,
  AOUR_inventory = aour_int
)
# Convert AOUR to carbon remineralization/export
# using O2:C = 1.45 (Anderson & Sarmiento, 1994)
# carbon export mol C m-2 yr-1
CO2_export <- O2_results$AOUR_inventory / 1.45
plot(O2_results$yr,CO2_export)


# # mean age vs. aou for each water mass
# lsw_upper <- d[d$sigma0 > 27 & d$sigma0 < 27.69 & d$CTDSAL < 34.9,]
# lsw_int <- d[d$sigma0 > 27.7 & d$sigma0 < 27.8 & d$CTDSAL < 34.9,]
# neadw <- d[d$sigma0 > 27.81 & d$sigma0 < 27.89,]
# dsow <- d[d$sigma0 > 27.89,]
# 
# par(mfrow = c(2,2), mar = c(3, 4, 2, 1) + 0.1)
# 
# yrs <- sort(unique(lsw_int$yr))
# 
# # cols <- colorRampPalette(c("blue", "red"))(length(yrs))
# cols <- colorRampPalette(c("steelblue", "white", "firebrick"))(length(yrs))
# 
# plot(lsw_int$AOU, lsw_int$Gamma,
#      col = cols[match(lsw_int$yr, yrs)],
#      pch = 16)
# 
# legend("topleft",
#        legend = yrs,
#        col = cols,
#        pch = 16,
#        cex = 0.7)

# # entering gibbs/arrhenius
# d$aour_mol02perkgpers <- d$AOUR * 10e-6 * (1/3.154e7)
# d$ln_aour <- log(d$aour_mol02perkgpers)
# d$oneovert <- 1/(d$pt*+273.15)
# 
# # # Zou et al 2024
# surf <- d[d$sigma0 > 27 & d$sigma0 < 27.69 & d$CTDSAL < 34.9,]
# lsw_int <- d[d$sigma0 > 27.7 & d$sigma0 < 27.8 & d$CTDSAL < 34.9,]
# neadw <- d[d$sigma0 > 27.81 & d$sigma0 < 27.89,]
# dsow <- d[d$sigma0 > 27.89,]
# 
# plot(neadw$oneovert,neadw$ln_aour)
# plot(lsw_int$oneovert,lsw_int$ln_aour)
# 
# neadw_yr <- neadw[neadw$yr==2025,]
# plot(neadw_yr$oneovert,neadw_yr$ln_aour)
# 
# lsw_int_yr <- lsw_int[lsw_int$yr==2016,]
# plot(lsw_int_yr$oneovert,lsw_int_yr$ln_aour, xlim = c(0.0009,0.0012))

#look at data
# plot(d$AOUR,-d$CTDPRS)
# da <- d[d$yr==2015,]
# points(da$AOUR,-da$CTDPRS, col = "red")
# 
# 
# cols <- colorRampPalette(c("lightblue","darkblue"))(100)
# cols <- colorRampPalette(c("red","blue"))(100)
# z <- cut(d$CTDPRS, 100)
# 
# plot(oneovert, ln_aour, pch = 16, col = cols[z])
# plot(d$CTDTMP, d$aour_mol02perkgpers, col = cols[z], pch = 16, xlab = "Temperature (°C)", ylab = "AOUR")
# 
# fit <- lm(ln_aour ~ oneovert, data = d)
# coef(fit)
# summary(fit)


