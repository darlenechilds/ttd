# ==========================================================
# Function: get_2026_data_oxygen.R
#
# Project:  ttd
# Purpose: get recent unsubmitted 2026 data from SRC
# 
# ==========================================================
get_2026_data_oxygen <- function(tracer){
  
  d <- read.csv("E:/A_docs/2026/2026_labsea/2026_labsea/do/JC291 AZOMP 2026/JC291_oxygen_processed.csv",stringsAsFactors = FALSE)
  
  s <- d[c("cruise_number","event","event","sample_id","date","time",
             "event_latitude","event_longitude","pr_dm","t090c","sal00","sal00","sal00",
             "sbeox0v", "sbeox0v", "do_umolperkg","do_umolperkg")]
    
    names(s) <- c("EXPOCODE","STNNBR","CASTNO","SAMPNO","DATE","TIME",
                  "LATITUDE","LONGITUDE","CTDPRS","CTDTMP","CTDSAL","SALNTY",
                  "SALNTY_FLAG_W","CTDOXY","CTDOXY_FLAG_W","OXYGEN","OXYGEN_FLAG_W")
    
    s$STNNBR <- NA
    s$SALNTY <- NA
    s$SALNTY_FLAG_W <- NA
    s$OXYGEN_FLAG_W <- NA
    s$DATE <- trimws(s$DATE)
    s$DATE <- format(as.Date(s$DATE, format = "%b %d %Y"), "%Y%m%d")
    
  return(s)
}

