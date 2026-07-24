 # ==========================================================
# Function: compute_pco2_input.r
#
# Project:  ttd
# Purpose: compute/reconstruct surface history of dic_Cant (umol per kg) using; 
#   gamma, pco2 solubilites,ta = 41.25 * Sal + 862.41 (raimondi et al., 2023)
# ==========================================================

 compute_pco2_input <- function(d, e){
   
   #merge IYs ts with atmospheric co2 data
   d <- merge(d, e, by = "year", all.x = TRUE)
   head(d)
   #fill in missing temp., sal.
   d$t <- na.approx(d$t, x = d$year, na.rm = FALSE)
   d$s <- na.approx(d$s, x = d$year, na.rm = FALSE)
   #fill in top row
   d$t[1] <- d$t[2]
   d$s[1] <- d$s[2]
   
   ta <- (41.25 * d$s + 862.41)/1e6
   
   carb_t <- carb(24, d$mean, ta, d$s,d$t) # cal chem in time
   dic_t <- carb_t$DIC
   carb_pi <- carb(24, 280, ta, d$s,d$t) #cal chem pre industrial 
   dic_pi <- carb_pi$DIC
   
   d$dic_cant <- (dic_t-dic_pi) * 1e6
   
   return(d)
   
   }