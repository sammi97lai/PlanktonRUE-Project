################################################################################
##########################    Data preparation   ###############################
################################################################################

library(dplyr)
library(tidyr)
library(brms)
library(corrplot)
library(car)

rm(list = ls())
#------------------------------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/RDATA")

#### make everything scaled .................................
load('plankton_RUE_data8_260916.RDATA')
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/full_traits_test/RDATA")

plankton_RUE_data_scaled_Zdiv <- plankton_RUE_data8 %>%
  mutate(across(c(Temperature, Salinity, pH, TotalNitrogen_unfiltered, 
                  MaxDepth, Zooplankton_MaxDepth, daylight_hours,
                  genus_richness, phyto_evenness, phyto_FEve_PD, phyto_FDis_PD,
                  cyano_prop),
                ~ as.numeric(scale(.))))

save(plankton_RUE_data_scaled_Zdiv, file = 'plankton_RUE_data_scaled_Zdiv_261126.RDATA')

plankton_RUE_data_scaled_RUE <- plankton_RUE_data8 %>%
  mutate(across(c(Temperature, Salinity, pH, TotalNitrogen_unfiltered, 
                  MaxDepth, Zooplankton_MaxDepth, daylight_hours,
                  genus_richness, phyto_evenness, 
                  phyto_FEve_PD, phyto_FDis_PD, cyano_prop,
                  species_richness, zoo_evenness, zoo_FEve, zoo_FDis),
                ~ as.numeric(scale(.))))

save(plankton_RUE_data_scaled_RUE, file = 'plankton_RUE_data_scaled_RUE_261126.RDATA')
