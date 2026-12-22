# 2024 section panel plots
# layout(matrix(c(1, 1,
#                 2, 3,
#                 4, 5), nrow = 3, byrow = TRUE))
# Save to a single PNG 
png("output/sf6_obs_panel.png", width = 1800, height = 1800, res = 200)

par(mfrow = c(3, 2),
    mar = c(4, 4, 3, 1),
    oma = c(3, 3, 3, 1))

source("E:/A_docs/2024/2024_Davis/mo/plot_chart.R")

plot.new()

text(0.5, 0.7, "2024 SF6 (fmol kg-1) Sections", cex = 1.8, font = 2)
text(0.5, 0.5, "Labrador Sea and Davis Strait", cex = 1.5)


source("analysis/sandbox/reporting/plot_sections_sf6_2024_nl.R")
mtext("A - Davis Strait Northern Line", side = 3, adj = 0, line = 0.5, font = 2)

source("analysis/sandbox/reporting/plot_sections_sf6_2024_ml.R")
mtext("B - Davis Strait Mooring Line", side = 3, adj = 0, line = 0.5, font = 2)

source("analysis/sandbox/reporting/plot_sections_sf6_2024_ls.R")
mtext("C - Davis Strait Lab. Sea Line", side = 3, adj = 0, line = 0.5, font = 2)

source("analysis/sandbox/reporting/plot_sections_sf6_2024_ar7w.R")
mtext("D - AR7W line", side = 3, adj = 0, line = 0.5, font = 2)

mtext("Distance (km)", side = 1, outer = TRUE, line = 2)
mtext("Pressure (dbar)", side = 2, outer = TRUE, line = 2)
dev.off()

