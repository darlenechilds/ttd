source("R/deep_conv_yrs.r")
d <- read.csv("data/results/col_inv_o2.csv")

e <- read.csv("data/results/f12_cant_col_inv.csv")

f <- read.csv("data/results/sf6_cant_col_inv.csv")
f <- f[!f$V1 == 2026,]

 par(mfrow = c(1,2), mar = c(5, 4, 2, 1) + 0.1)

plot(d$V1,d$V2, type = "b", pch = 16,
     xlab = "Year", ylim = c(1000,1200),
     ylab = expression("Col. Inv.(mol m"^-2*")"),
     main = expression("Labrador Sea " * O[2] * " Inventory"))
deep_conv_yrs()

plot(e$V1,e$V2, type = "b", pch = 17, ylim = c(110,190),
     xlab = "Year",
     ylab = "Mol m-2",
     main = expression("Labrador Sea " * C[ant] * " Inventory"))
deep_conv_yrs()

points(f$V1,f$V2, type = "b", pch = 16, col = "blue")
legend("topleft",c("gamma-CFC12", "gamma-sf6"), pch = 16, col = c("black","blue"))
