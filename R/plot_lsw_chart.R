# ==========================================================
# Function: plot_lsw_chart.R
#
# Project:  ttd
# Purpose: Plot research area, AR7W
# # ==========================================================

plot_lsw_chart <- function(d){
  
  data(coastlineWorldMedium, package="ocedata")
  # get bathymetry data
  b = getNOAA.bathy(lon1 = -71, lon2 = -40, lat1 = 40, lat2 = 65,
                  resolution = 4)

  bathyLon = as.numeric(rownames(b))
  bathyLat = as.numeric(colnames(b))
  bathyZ = as.numeric(b)
  dim(bathyZ) = dim(b)

  # get lsw centre
  d <- get_ar7w(d)
  dcentre <- d[d$LATITUDE > 56 & d$LATITUDE < 60,]
  dcentre <- dcentre[dcentre$LONGITUDE > -54.5 & dcentre$LONGITUDE < -45,]
  
  par(mar=c(4,4,1,1),mfrow=c(1,1))
  
  plot(coastlineWorldMedium,longitudelim = c(-70, -40),latitudelim = c(50, 60))
  # plot(coastlineWorldMedium, clongitude=-57, clatitude= 55.5, span=3000)
  points(d$LONGITUDE,d$LATITUDE)
  points(dcentre$LONGITUDE,dcentre$LATITUDE, col = "red", pch = 16)


# plot bathymetry
contour(bathyLon,bathyLat,bathyZ,
        levels = c(-100, -250, -1000, -1500, -2000, -2500, -3000, 3500),
        lwd = c(1, 1, 2, 2, 3),
        lty = c(3, 1, 3, 1, 3),
        drawlabels = F, add = TRUE, col = 'darkgray')

# add depth legend
legend("bottomleft", seg.len = 3, cex = 0.8,
       lwd = c(1, 1, 2, 2, 3),
       lty = c(3, 1, 3, 1, 3),
       legend = c("100", "250", "1000","1500", "2000", "2500", "3000", "3500"),
       col = 'darkgray', title = "Depth [m]", bg= "white")

}
