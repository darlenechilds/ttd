# ==========================================================
# Function: deep_conv_yrs.R
#
# Project:  ttd
# Purpose:add deep convection years to a plot
# 
# ==========================================================

deep_conv_yrs <- function(){


  rect(xleft = 1989,ybottom = par("usr")[3],xright = 1997,
     ytop = par("usr")[4],col = rgb(0.8, 0.8, 0.8, 0.4),border = NA)

  rect(xleft = 2000,ybottom = par("usr")[3],xright = 2006,
       ytop = par("usr")[4],col = rgb(0.8, 0.8, 0.8, 0.4),border = NA)
  

  rect(xleft = 2007.9,ybottom = par("usr")[3],xright = 2008.9,
     ytop = par("usr")[4],col = rgb(0.8, 0.8, 0.8, 0.4),border = NA)

  rect(xleft = 2012,ybottom = par("usr")[3],xright = 2020,
     ytop = par("usr")[4],col = rgb(0.8, 0.8, 0.8, 0.4),border = NA)

  rect(xleft = 2021.9,ybottom = par("usr")[3],xright = 2022.9,
     ytop = par("usr")[4],col = rgb(0.8, 0.8, 0.8, 0.4),border = NA)

}