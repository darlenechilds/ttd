# ==========================================================
# Function: clean_tracer_cfc12()
# Project: ttd 
# ==========================================================
clean_tracer_cfc12<- function(d) {
  
  d <- d[c("EXPOCODE","STNNBR","CASTNO","SAMPNO","DATE","TIME",
           "LATITUDE","LONGITUDE","CTDPRS","CTDTMP","CTDSAL","SALNTY","SALNTY_FLAG_W",
           "CFC12","CFC12_FLAG_W")]
  numeric_cols <- c("STNNBR","LATITUDE", "LONGITUDE", "CTDPRS", "CTDTMP", "CTDSAL",
                    "SALNTY",  "CFC12")
  d[numeric_cols] <- lapply(d[numeric_cols], as.numeric)
  
  
  # get 2025 before it gets flagged out  
  d_2025 <- d[d$EXPOCODE=="35A320250427",]
  
  # get good data (ocads flags; 2 = good, duplicate mean = 6)
  d <- d[d$CFC12_FLAG_W ==2 | d$CFC12_FLAG_W==6, ]
  
  #ocads have not flagged 2025 yet so it needs to be put back into the dataframe
  d <- rbind(d,d_2025)
  
  #remove do = 0, -999
  d <- d[!d$CFC12==0, ]
  d$CFC12[d$CFC12 == -999] <- NA
  d <- d[!is.na(d$CFC12), ]
  
  #found while plotting profiles
  d <- d[!d$SAMPNO==158456,]
  d <- d[!d$SAMPNO %in% c(437822, 437823, 437824, 437825, 437826, 437827, 437828, 437829,
                          437830, 437831, 437832, 437833, 437834),]
  d <- d[!d$SAMPNO==515681,]
  
  # found more while looking at earlier years and computing mean profiles
  # 1994 - 2 systems one seems to be better preforming than the other... 
  d <- d[!d$SAMPNO %in% c(140560,140481, 140512, 140513, 140514, 140515, 140516, 140481,140391, 140368),]
  
  
  
  #found while computing gamma
  d <- d[!d$SAMPNO %in% c(437855, 437849, 437854, 437851, 437853, 437852), ]
  d <- d[!is.na(d$CFC12), ]
  
  # remove 2023
  d <- d[!d$EXPOCODE=="18QL20230524",]
  
  # add corrected 2022 f12 (reprocessed a calibration error for ar7w only at this point)
  # rows to replace
  d1 <- subset(d, EXPOCODE == "33AT20220504" & LATITUDE > 50)
  # load new values
  e <- read.csv("data/raw/f12_2022_repo.csv")
  d1$CFC12 <- e$CFC12
  # remove those exact samples
  d <- d[!d$SAMPNO %in% d1$SAMPNO, ]
  # add updated versions
  d <- rbind(d, d1)
  # sort
  d <- d[order(d$SAMPNO), ]

  # #potential offset test in 2025
  # d_2025 <- d[d$EXPOCODE=="35A320250427",]
  # d_2025$CFC12 <- d_2025$CFC12+(-0.166 + 0.210*d_2025$CFC12)
  # d <- d[!d$EXPOCODE=="35A320250427",]
  # d <- rbind(d,d_2025)

  return(d)
}
