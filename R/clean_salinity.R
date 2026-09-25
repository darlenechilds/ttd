# ==========================================================
# Function: clean_salinity()
# Project: ttd 
# ==========================================================
clean_salinity<- function(d) {
  
  d <- d[c("EXPOCODE","STNNBR","CASTNO","SAMPNO","DATE","TIME",
           "LATITUDE","LONGITUDE","CTDPRS","CTDTMP","CTDSAL","SALNTY","SALNTY_FLAG_W")]
  
  numeric_cols <- c("STNNBR","LATITUDE", "LONGITUDE", "CTDPRS", "CTDTMP", "CTDSAL",
                    "SALNTY")
  d[numeric_cols] <- lapply(d[numeric_cols], as.numeric)
  
  
  # get 2025 before it gets flagged out  
  d_2025 <- d[d$EXPOCODE=="35A320250427",]
  
  # get good data (ocads flags; 2 = good, duplicate mean = 6)
  # d <- d[d$CFC12_FLAG_W ==2 | d$CFC12_FLAG_W==6, ]
  
  #ocads have not flagged 2025 yet so it needs to be put back into the dataframe
  # d <- rbind(d,d_2025)
  
  #remove do = 0, -999
  d <- d[!d$SALNTY==0, ]
  d$SALNTY[d$SALNTY == -999] <- NA
  d <- d[!is.na(d$SALNTY), ]
  
  
  return(d)
}
