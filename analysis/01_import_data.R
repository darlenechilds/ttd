# ==========================================================
# Script: 01_import_data.R
#
# Project:  ttd
# Purpose:
# Import all raw datasets required for the TTD analysis.
#
# Inputs: Ocads/noaa (see raw/urls_ocads.csv/get_noaa_atm) 
#
# Outputs:
#   data/processed/
# ==========================================================

#libaries
library(oce)

#functions
source("R/read_ocads.r")
source("R/read_ocads_file.r")
source("R/clean_salinity.r")
source("R/clean_o2.r")
source("R/clean_tracer_cfc12.r")
source("R/clean_tracer_sf6.r")
source("R/clean_carbon_ta.r")
source("R/clean_carbon_tic.r")
source("R/get_noaa_atm_sf6.r")
source("R/get_noaa_atm_f12.r")
source("R/get_2026_data.r")
source("R/get_2026_data_oxygen.r")
source("R/adjust_glodap.R")

#ocads data
ocadsFile <- "data/processed/ocads.rds"
if(file.exists(ocadsFile)){
  d <- readRDS("data/processed/ocads.rds")  # load ocads file if already compiled
} else {
d <- read.csv("data/raw/ocads_urls.csv")
urls <- d$url
ocads_list <- lapply(urls, read_ocads_file)  # read every OCADS file
ocads <- do.call(rbind, ocads_list)  # combine into one dataframe
saveRDS(ocads, "data/processed/ocads.rds")  #Save ocads data
d <- readRDS("data/processed/ocads.rds")
}

# load glodap v3 adjustments
g_adj <- read.csv("data/raw/glodapv3_adjustments_last_updated_on_2026_08_11.csv", skip = 2, header = T)
g_adj$yr <- as.numeric((substr(g_adj$cruise_expocode,5,8))) 
g_adj <- g_adj[order(g_adj$yr),]

# Correct EXPOCODEs
d$EXPOCODE <- trimws(d$EXPOCODE)
d$EXPOCODE[d$EXPOCODE == "18HU95011_1"] <- "18HU19950607"
d$EXPOCODE[d$EXPOCODE == "18HU98023_1"] <- "18HU19980622"


# Convert salinity to numeric & apply adjustments
d$SALNTY <- as.numeric(trimws(d$SALNTY))
d <- adjust_glodap(d, g_adj, "SALNTY", "salinity_adj", "+")


# #get/clean O2 data
o2 <- clean_o2(d)
#add 2026 data 
# o2_2026 <- get_2026_data_oxygen("o2")
# o2 <- rbind(o2,o2_2026)

#get/clean tracer data
f12 <- clean_tracer_cfc12(d)
sf6 <- clean_tracer_sf6(d)
# 
#add 2026 data from SRC and add to datafile
# f12_2026 <- get_2026_data("f12")
# sf6_2026 <- get_2026_data("sf6")
# f12 <- rbind(f12,f12_2026)
# sf6 <- rbind(sf6,sf6_2026)

#get/clean carbon data
# ta <- clean_carbon_ta(d)
# tic <- clean_carbon_tic(d)

#atmospheric histories
# sf6_atm <- get_noaa_atm_sf6()
# f12_atm <- get_noaa_atm_f12()
# pco2_atm <- read.csv("https://gml.noaa.gov/webdata/ccgg/trends/co2/co2_annmean_gl.csv", stringsAsFactors = F, skip = 37)
#add 2026
# pco2_2026 <- c(2026,426.69, 0.05)
# pco2_atm <- rbind(pco2_atm,pco2_2026)


# apply glodap adjustments
# Oxygen
# o2 <- adjust_glodap(o2, g_adj, "OXYGEN", "oxygen_adj", "*")
# CFC-12
# f12 <- adjust_glodap(f12, g_adj, "CFC12", "cfc12_adj", "*")


#save datasets
# write.csv(o2,"data/processed/ocads_clean_o2.csv", row.names = F)
write.csv(f12,"data/processed/ocads_clean_f12.csv", row.names = F)
# write.csv(sf6,"data/processed/ocads_clean_sf6.csv", row.names = F)
# write.csv(ta,"data/processed/ocads_clean_ta.csv", row.names = F)
# write.csv(tic,"data/processed/ocads_clean_tic.csv", row.names = F)
# write.csv(f12_atm,"data/processed/noaa_f12_atm.csv", row.names = F)
# write.csv(sf6_atm,"data/processed/noaa_sf6_atm.csv", row.names = F)
# write.csv(pco2_atm,"data/processed/noaa_pco2_atm.csv", row.names = F)

