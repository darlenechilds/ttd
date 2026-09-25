## plot section of Cant

rm(list = ls())

library(oce)
library(akima)
library(fields)
library(viridis)

earthDist <- function (lon1, lat1, lon2, lat2){
  rad <- pi/180
  a1 <- lat1 * rad
  a2 <- lon1 * rad
  b1 <- lat2 * rad
  b2 <- lon2 * rad
  dlon <- b2 - a2
  dlat <- b1 - a1
  a <- (sin(dlat/2))^2 + cos(a1) * cos(b1) * (sin(dlon/2))^2
  c <- 2 * atan2(sqrt(a), sqrt(1 - a))
  R <- 6378.145
  d <- R * c
  return(d)}

d <- read.csv("data/results/sf6_cant.csv", stringsAsFactors = F)
d <- d[d$yr==2026,]

head(d)  

long1 <- -55.5448
lat1 <- 53.6805
d$dist <- earthDist(long1,lat1,d$LONGITUDE,d$LATITUDE)

range(d$dist)

interp_cant <- with(d, interp(x = dist, y = CTDPRS, z = Cant, duplicate = "mean"))
levels = seq(0, 4, by = 0.1)
filled.contour(
  interp_cant$x, interp_cant$y, interp_cant$z,
  color.palette = colorRampPalette(
    c("#081d58","#225ea8","#41b6c4","#a1dab4",
      "#ffffcc")
  ),
  # color.palette = colorRampPalette(
  #   c("midnightblue","royalblue","turquoise","yellow")),
  # color.palette = colorRampPalette(
  #   c("blue", "white", "red")),
  ylim = rev(c(0,3800)),
  xlab = "Distance",
  ylab = "Pressure (dbar)"
)
text(100,3500,paste("2026","sf6 (fmol kg-1)"))

# 
# # duplicate precision
# #find dups
# tab <- table(d$sample_id)
# dup_ids <- names(tab[tab > 1])
# dups <- d[d$sample_id %in% dup_ids, ]
# 
# #sf6
# dups <- dups[order(dups$sample_id), ]
# split_dups <- split(dups$sf6_fmolperkg, dups$sample_id)
# diffs <- sapply(split_dups, function(x) x[1] - x[2])
# rel_diff <- sapply(split_dups, function(x) {
#   abs(x[1] - x[2]) / mean(x) * 100})
# 
# mean_conc <- sapply(split_dups, mean)
# plot(mean_conc,
#      rel_diff,
#      pch = 16,
#      xlab = "Mean SF6 concentration",
#      ylab = "Relative difference (%)")
# 
# mean(rel_diff)
# hist(rel_diff)
# summary(rel_diff)
# 
# n <- length(diffs)
# precision <- sqrt(sum(diffs^2) / (2 * n))
# precision
# 
# #f12
# dups <- dups[order(dups$sample_id), ]
# split_dups <- split(dups$f12_pmolperkg, dups$sample_id)
# diffs <- sapply(split_dups, function(x) x[1] - x[2])
# rel_diff <- sapply(split_dups, function(x) {
#   abs(x[1] - x[2]) / mean(x) * 100})
# 
# mean_conc <- sapply(split_dups, mean)
# plot(mean_conc,
#      rel_diff,
#      pch = 16,
#      xlab = "Mean SF6 concentration",
#      ylab = "Relative difference (%)")
# 
# mean(rel_diff)
# hist(rel_diff)
# summary(rel_diff)
# 
# n <- length(diffs)
# precision <- sqrt(sum(diffs^2) / (2 * n))
# precision
# 
# 
# 
# 
# 
# d_centre <- d[d$eventLatitude > 56 & d$eventLatitude <59.1,]
# plot(d_centre$sf6_fmolperkg,-d_centre$PrDM)
# plot(d_centre$sf6_fmolperkg,d_centre$sigma2)
# 
# plot(d_centre$ct,d_centre$sigma2)
# plot(d_centre$sa,d_centre$sigma2)
# plot(d_centre$Sbeox0,d_centre$sigma2)
# # 
# # mean_centre <- aggregate(sf6_fmolperkg ~ PrDM, 
# #                          data = d_centre, FUN = function(x) mean(x, rm.na = TRUE))
# # plot(mean_centre$sf6_fmolperkg,mean_centre$PrDM,
# #      ylim = rev(c(0,3800)),  xlab = "SF6", ylab = "Distance (dbar")
# # 
# # 
# # d_centre$pbin <- round(d_centre$PrDM / 100) * 100
# # mean_centre <- aggregate(sf6_fmolperkg ~ pbin, 
# #                          data = d_centre, FUN = function(x) mean(x, rm.na = TRUE))
# # plot(mean_centre$sf6_fmolperkg,mean_centre$pbin, type = "l",
# #      ylim = rev(c(0,3800)),  xlab = "SF6", ylab = "Distance (dbar")
# # 
