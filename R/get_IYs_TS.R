# ==========================================================
# Function: get_IYs_TS.r
#
# Project:  ttd
# Purpose:  get Igors digitiZed data from his nature paper
# ==========================================================

get_IYs_TS <- function(){


es <- read.csv("archive/data/raw/sal_Fig8_Yashayaev2023.csv",stringsAsFactors = F)
et <- read.csv("archive/data/raw/CT_Fig8_Yashayaev2023.csv",stringsAsFactors = F)
es$yr <- floor(es$x)
et$yr <- floor(et$x)
e <- merge(et,es,by = "yr")  # dropping some data... may have to revisit
e <- cbind.data.frame(e$yr,e$y.x,e$y.y)
colnames(e) <- c("year","t","s")

return(e)
}