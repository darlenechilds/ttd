# ==========================================================
# Function: clean_O2()
# Project: ttd 
# ==========================================================
clean_o2 <- function(d) {
  
  d <- d[c("EXPOCODE","STNNBR","CASTNO","SAMPNO","DATE","TIME",
      "LATITUDE","LONGITUDE","CTDPRS","CTDTMP","CTDSAL","SALNTY","SALNTY_FLAG_W",
      "CTDOXY","CTDOXY_FLAG_W","OXYGEN","OXYGEN_FLAG_W")]
  numeric_cols <- c("STNNBR","LATITUDE", "LONGITUDE", "CTDPRS", "CTDTMP", "CTDSAL",
    "SALNTY", "CTDOXY", "OXYGEN")
  d[numeric_cols] <- lapply(d[numeric_cols], as.numeric)
  d <- d[d$OXYGEN_FLAG_W==2 | d$OXYGEN_FLAG_W==6, ]

  #remove do = 0, -999
  d$OXYGEN[d$OXYGEN == -999] <- NA
  d <- d[!is.na(d$OXYGEN), ]
  
  # 2022 do data in ml/l
  # get 2022 data
  d1 <- d[d$EXPOCODE=="33AT20220504",]
  #convert DO ml/l to umol/kg (1 kg/m^3 = 0.001 kg/L) 
  theta <- swTheta(d1$CTDSAL, d1$CTDTMP, d1$CTDPRS, referencePressure = 0)
  dens <- (swRho(d1$CTDSAL,theta,d1$CTDPRS))/1000  # kg/L
  conv <-  44.66 #(1 ml O2 = 44.66 umol O2 @ stp, derived from gas law, molar volume, 1 mole of O2 = 22.4 L, 1/22.3916*10^6)
  d1$OXYGEN <- d1$OXYGEN*conv/dens
  d1$CTDOXY <- d1$CTDOXY*conv/dens
    # remove 2022
  d <- d[!d$EXPOCODE=="33AT20220504",]
  # add 2022 back in
  d <- rbind.data.frame(d,d1)
 
  # ctd salinity missing for 1997
  d2 <- d[d$EXPOCODE=="  18HU19970509",]
  d2$CTDSAL <- d2$SALNTY
  d2$CTDSAL[d2$CTDSAL == -999] <- NA
  d2 <- d2[!is.na(d2$CTDSAL), ]
  d <- d[!d$EXPOCODE=="  18HU19970509",]
  # add 1997 back in
  d <- rbind.data.frame(d,d2)

  #outliers found while qcing
  d <- d[!d$SAMPNO %in% c(515663, 515743, 515743, 516052, 516091, 516088, 516127, 516358),]
  d <- d[!d$SAMPNO %in% c(498832, 498834, 498836, 498837, 498839, 498841, 498842, 498844, 498846,
                          498849, 498850, 498851, 498854, 498853),]
  d <- d[!d$SAMPNO %in% c(380640, 380234),]
  d <- d[!d$SAMPNO %in% c(437659, 437822, 437823, 437824, 437826),]

  d <- d[!d$SAMPNO %in% c(516052,515753,515605,516470,516091,515743,515663,516358,516290,515776,
             506325,505781,505770,505716,505633,499456,499436,499388,499388,499373,
             499350,499318,499202,498954,498947,498909,498829,492854,476824,476786,
             476671,438002,437779,437659,433655,407942,408200,438043,437756,437757,
             498922,437946),]

  ind2 <- which(d$CASTNO==201)
  d <- d[-ind2,]
  ind4 <- which(d$CASTNO==14)
  d <- d[-ind4,]

  #earlier years
  d <- d[!d$SAMPNO %in% c(111076,111076, 111108, 111109, 111082, 111135,158366,
                          214293, 214052, 214386, 213980, 214385,229413,229500,
                          229472, 378821, 392657, 392289, 437834, 437833, 437723,
                          438072, 437832, 437831, 437829, 477203, 476548, 477041,
                          477199, 477338, 476620, 505856, 477041, 437829,229634 ),]



  return(d)
}

