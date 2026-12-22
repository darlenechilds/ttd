source("R/deep_conv_yrs.r")
# d <- read.csv("data/results/col_inv_o2.csv")

png("output/Cant_inventories_timeseries.png", width = 1800, height = 1800, res = 200)

e <- read.csv("data/results/f12_80gamma_cant_inv.csv")
f <- read.csv("data/results/sf6_80gamma_cant_inv.csv")

# calculate bias and error
d <- merge(f,e, by = "V1")
colnames(d) <- c("yr", "cant_f12","cant_sf6")
uyear <- d$yr
s <- NULL
for (i in uyear){
  g <- d[d$yr==i,]
  bias <- mean(g$cant_sf6 - g$cant_f12, na.rm = TRUE)
  rmse <- sqrt(mean((g$cant_f12 - g$cant_sf6)^2, na.rm = TRUE))
  data <- c(i, bias, rmse)  
  names(data) <- c("year","bias","rmse")
  s <- as.data.frame(rbind(s, data))
}


layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE),  heights = c(2, 1),
       widths = c(1, 1))
# Cant inventory
plot(e$V1, e$V2, type = "b", pch = 17, ylim = c(80, 220),
     xlab = "Year",
     ylab = expression(Mol~m^{-2}),
     main = expression("Labrador Sea " * C[ant] * " Inventory"))
points(f$V1,f$V2, type = "b", pch = 16, col = "blue")
deep_conv_yrs()
legend("topleft",c("Gamma-CFC12", "Gamma-sf6"), pch = 16, col = c("black","blue"))

# Panel 2: Difference

par(mar = c(4, 4, 1, 1))
plot(s$year,s$bias, type = "b", pch = 16, ylim = c(-10,30), ylab = "CantSF6 - CantCFC12", xlab = "Year")
abline(h = 0, lty = 2, col = "grey50")
# Panel 3: RMSE
par(mar = c(4, 4, 1, 1))
plot(s$year,s$rmse, type = "b", pch = 16, ylim = c(-10,30), ylab = "RMSE", xlab = "Year")
abline(h = 0, lty = 2, col = "grey50")

dev.off()
