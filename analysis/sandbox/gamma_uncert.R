# rm(list = ls())

d_all <- read.csv("data/results/all_results_uncert.csv")

# tr <- "f12"
d <- d_all[d_all$tracer == tr, ]
uwm <- unique(d$water_mass)

par(mfrow = c(2,2))
par(mar = c(4, 4, 2, 1))
for (j in seq_along(uwm)) {
  
  wm <- uwm[j]
  d_wm <- d[d$water_mass == wm, ]
  
  scenarios <- unique(d_wm$scenario)
  cols <- 1:length(scenarios)
  
  plot(NA, 
       xlim =c(1992,2027),
       ylim = range(d_wm$Gamma, na.rm = T),
       xlab = "Year", 
       ylab = expression(Gamma~"(years)"),  
       main = paste(wm, "-", tr))
  
  for (i in seq_along(scenarios)) {
    
    tmp <- d_wm[d_wm$scenario == scenarios[i], ]
    tmp <- tmp[order(tmp$yr), ]
    
    lines(tmp$yr, tmp$Gamma, 
          type = "b", col = cols[i], pch = i)
  }
  if (j == 1) {
    legend("topleft", legend = scenarios, 
           col = cols, pch = seq_along(scenarios), 
           lty = 0.5, cex = 0.8, bty = "n")
  }
  
}

