# compile standards and plot to detect drift

rm(list = ls())
library(dplyr)
library(stringr)


#2025
path <- "E:/A_docs/2025/2025_labSea/2025_labsea/calibrations/"
files <- list.files(path = path, pattern = 'cal.*.csv', full.names = TRUE)

#2026
path <- "E:/A_docs/2026/2026_labsea/2026_labsea/tracers/reprocessing_16072026/DATA/"
files <- list.files(path = path, pattern = 'p_cal_.*\\.txt', full.names = TRUE)

#2024
s <- read.csv("data/raw/cal_slopes/calibrations_2024.csv")

is_slope <- grepl("SLOPE", s$Moles.SF6)

slopes <- s[is_slope, ]
colnames(slopes)
slopes <- slopes[,c("PH.SF6","PA.F12")]
colnames(slopes) <- c("sf6_slope", "f12_slope")
slopes$cal <- 1:nrow(slopes)
plot(slopes$cal,slopes$sf6_slope)
write.csv(slopes, "data/raw/cal_slopes/slopes_2024.csv", row.names = F)

s <- s[!is_slope, ]


s <- NULL
for (i in 1:length(files)){
  d <- read.csv(files[i], header = T, stringsAsFactors = F)
  d$vol_L <- c(0.000000, 0.000583, 0.001024, 0.001562, 0.002022, 0.002561,
  0.015320, 0.030640)
  s <- rbind(s,d)  
}
head(s)

s$date <- substr(s$X,1,11)
# s$date[s$date == "blank" | is.na(s$date)] <- s$date[2]

s$std <- substr(s$X,12,17)

s$std_conc <- as.numeric(substr(s$std, 4, 6))
s$std_conc[is.na(s$std_conc)] <- 0

s$T_k <- s$temp+273.15
s$pres_mbar <- s$pres+2
s$pres_atm <- s$pres_mbar*0.0009872

write.csv(s, "data/raw/cal_slopes/calibrations_2025.csv", row.names = F)


#sf6
s_sf6 <- s[s$std_conc<100,]
plot(s_sf6$std_conc,s_sf6$height_sf6)

R <- 0.08206
sf6_mr <- 0.00000000001362  #standard Dt0050806 mixing ratio

s_sf6$moles_sf6 <- s_sf6$vol_L*s_sf6$pres_atm*sf6_mr/(R*s_sf6$T_k)
z <- lm(s_sf6$moles_sf6~s_sf6$height_sf6)

# par(mfrow = c(1,2), mar = c(5, 2, 3, 1 ))
plot(s_sf6$height_sf6,s_sf6$moles_sf6, pch = 19)
abline(z)
text(2000,4e-16,round(summary(z)$adj.r,4))
lmres <- coef( lm(s_sf6$moles_sf6~s_sf6$Height.SF6))
slope_sf6 <- lmres[2]
text(2000,5e-16,round(slope_sf6,22))

udate <- unique(s_sf6$date)
i <- udate[7]
f <- NULL

for (i in udate) {
  e <- s_sf6[s_sf6$date == i, ]
  lmres <- coef(lm(e$moles_sf6 ~ e$height_sf6))
  slope_sf6 <- lmres[2]
  
  f <- rbind(f, data.frame(date = i, slope_sf6 = slope_sf6))
}

f$cal <- 1:nrow(f)

plot(f$cal,f$slope_sf6)


write.csv(f, "data/raw/cal_slopes/sf6_2026.csv", row.names = F)


#cfc12
# plot(s$std_conc,s$area_f12)

f12_mr <- 0.0000000005209   #standard Dt0050806 mixing ratio

s$moles_f12 <- s$vol_L*s$pres_atm*f12_mr/(R*s$T_k)
z <- lm(s$moles_f12~s$area_f12)

plot(s$area_f12,s$moles_f12, pch = 19, main = cal)
abline(z)
text(100000,0.00000000000001,round(summary(z)$adj.r,4))
lmres <- coef( lm(s$moles_f12~s$area_f12))
slope_f12 <- lmres[2]
text(100000,0.00000000000005,round(slope_f12,22))

udate <- unique(s$date)
i <- udate[7]
f <- NULL

for (i in udate) {
  e <- s[s$date == i, ]
  lmres <- coef(lm(e$moles_f12 ~ e$area_f12))
  slope_f12 <- lmres[2]
  
  f <- rbind(f, data.frame(date = i, slope_f12 = slope_f12))
}

f$cal <- 1:nrow(f)

plot(f$cal,f$slope_f12)

write.csv(f, "data/raw/cal_slopes/F12_2026.csv", row.names = F)

#######################################################
#compare calibration slopes
rm(list = ls())

g <- read.csv("data/raw/cal_slopes/slopes_2024.csv")

d <- read.csv("data/raw/cal_slopes/F12_2025.csv")
s <- read.csv("data/raw/cal_slopes/sf6_2025.csv")

e <- read.csv("data/raw/cal_slopes/F12_2026.csv")
f <- read.csv("data/raw/cal_slopes/sf6_2026.csv")

  
#plot f12
par(mfrow = c(1,2), mar = c(5, 2, 3, 1 ))
plot(g$cal,g$f12_slope, pch = 16, main = "cfc12 slopes", ylim = c(range(d$slope_f12)),
    ylab = "CFC12 Slope", xlab = "Calibration No.")
points(d$cal,d$slope_f12, pch = 16, col = "green")
points(e$cal,e$slope_f12, pch = 16, col = "blue")

legend("topleft",
      legend = c("2024", "2025", "2026"),
      pch = 16,
      col = c("black", "green","blue"))

#plot sf6
plot(g$cal,g$sf6_slope, pch = 16, main = "sf6 slopes", ylim = c(3.6e-19,5.4e-19),
     ylab = "CFC12 Slope", xlab = "Calibration No.")
points(s$cal,s$slope_sf6, pch = 16, col = "green")
points(f$cal,f$slope_sf6, pch = 16, col = "blue")

f12_2024 <- c(
    mean = mean(g$f12_slope, na.rm = TRUE),
    SD = sd(g$f12_slope, na.rm = TRUE),
    CV = sd(g$f12_slope, na.rm = TRUE) / mean(g$f12_slope, na.rm = TRUE) * 100,
    min = min(g$f12_slope, na.rm = TRUE),
    max = max(g$f12_slope, na.rm = TRUE)
  )

f12_2025 <- c(
  mean = mean(d$slope_f12, na.rm = TRUE),
  SD = sd(d$slope_f12, na.rm = TRUE),
  CV = sd(d$slope_f12, na.rm = TRUE) / mean(d$slope_f12, na.rm = TRUE) * 100,
  min = min(d$slope_f12, na.rm = TRUE),
  max = max(d$slope_f12, na.rm = TRUE)
)

f12_2026 <- c(
  mean = mean(e$slope_f12, na.rm = TRUE),
  SD = sd(e$slope_f12, na.rm = TRUE),
  CV = sd(e$slope_f12, na.rm = TRUE) / mean(e$slope_f12, na.rm = TRUE) * 100,
  min = min(e$slope_f12, na.rm = TRUE),
  max = max(e$slope_f12, na.rm = TRUE)
)

f12_stats <- rbind(f12_2024,f12_2025,f12_2026)


sf6_2024 <- c(
  mean = mean(g$sf6_slope, na.rm = TRUE),
  SD = sd(g$sf6_slope, na.rm = TRUE),
  CV = sd(g$sf6_slope, na.rm = TRUE) / mean(g$sf6_slope, na.rm = TRUE) * 100,
  min = min(g$sf6_slope, na.rm = TRUE),
  max = max(g$sf6_slope, na.rm = TRUE)
)
sf6_2025 <- c(
  mean = mean(s$slope_sf6, na.rm = TRUE),
  SD = sd(s$slope_sf6, na.rm = TRUE),
  CV = sd(s$slope_sf6, na.rm = TRUE) / mean(g$sf6_slope, na.rm = TRUE) * 100,
  min = min(s$slope_sf6, na.rm = TRUE),
  max = max(s$slope_sf6, na.rm = TRUE)
)
sf6_2026 <- c(
  mean = mean(f$slope_sf6, na.rm = TRUE),
  SD = sd(f$slope_sf6, na.rm = TRUE),
  CV = sd(f$slope_sf6, na.rm = TRUE) / mean(f$slope_sf6, na.rm = TRUE) * 100,
  min = min(f$slope_sf6, na.rm = TRUE),
  max = max(f$slope_sf6, na.rm = TRUE)
)
sf6_stats <- rbind(sf6_2024,sf6_2025,sf6_2026)
