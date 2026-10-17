ss <- c(36,31,19)
xs <- c(0.5,-1.7,-3.1)
f <- c(0.05, 0.4, 0.55)

sobs <- f[1]*ss[1]+f[2]*ss[2]+f[3]*ss[3]
xobs <- f[1]*xs[1]+f[2]*xs[2]+f[3]*xs[3]


m <- rbind(c(1,1,1),ss,xs)
o <- rbind(1,sobs,xobs)

plot(ss,xs,type = "n")
polygon(ss,xs)

fp <- t(solve(m,o))
mean(abs(fp-f))
n <- 100
err <- c(0.5,2)
set.seed(5321)
fp <- matrix(NA, nrow = n, ncol = 3)
for (i in 1:n){
  sp <- sobs + rnorm  (n = 1, sd= abs(sobs) * err[1]/100)
  xp <- xobs + rnorm (n = 1, sd = abs(xobs) * err[2]/100)
  points(sp,xp, cex = 3/4)
  fp[i,] <- t(solve(m,o))
}
hist(fp)
boxplot(fp, notch= TRUE, ylab = "mass fraction")
