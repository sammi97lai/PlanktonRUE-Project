######################### Diversity metric calculations #####################################

library(dplyr)
library(readxl)
library(tidyr)
library(vegan)
library(FD)

rm(list = ls())

setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA")

############## Hill Diversity, Genus richness and Rarity-weighted Richness #################----------------------------------
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/RDATA")
load('filtered_biomass_env_data.RDATA')
# load('non_filtered_biomass_data.RDATA') #include rare species

setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA")

bio_data <- filtered_biomass_env_data[-c(1:17)] #keep only abundance data, remove env factors#

filtered_biomass_env_data2 <- filtered_biomass_env_data #make new data set

#Genus richness#
# Calculate genus richness per sample
filtered_biomass_env_data2$genus_richness <- apply(bio_data, 1, function(x) sum(x > 0))


save(filtered_biomass_env_data2, file = 'filtered_biomass_env_data2.RDATA')


#####################################################################################################
###############Functional diversity - functional evenness and disparity ###########################------------------
#calculating functional diversity#..........................................
rm(list = ls())
setwd("~/GitHub/PlanktonRUE-Project/Data/Phytoplankton/Phytoplankton_functional_traits/RDATA_and_csv")
Biomass <- read.csv("biomass.csv", header = T, row.names = 1, check.names=FALSE)
Traits <- read.csv("new_Traits_260306.csv", header = T, row.names = 1)

### filter out traits and calculate FD for:
# response for phyto div model
Traits_phytodiv <- Traits #all traits included
dist.traits <- gowdis(Traits_phytodiv) #with gower distance#
Phyto_PA <- (Biomass > 0) * 1 #change to PA data
dbFD_trait_phytodiv <- dbFD(dist.traits, Phyto_PA, corr = "cailliez",
                   calc.FDiv = TRUE, #calc.FGR = TRUE,
                   calc.FRic = TRUE, calc.CWM = FALSE)
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA")
save(dbFD_trait_phytodiv, file = 'FD_traits_phytodiv_biomass_261122.RDATA')

load('FD_traits_phytodiv_biomass_261122.RDATA')
par(mfrow=c(2,2))
hist(dbFD_trait_phytodiv$FEve)
hist(dbFD_trait_phytodiv$FDiv) 
hist(dbFD_trait_phytodiv$FDis)
hist(dbFD_trait_phytodiv$RaoQ)

Divphyto_PD = data.frame(phyto_FEve_PD = dbFD_trait_phytodiv$FEve,
                         phyto_FDis_PD = dbFD_trait_phytodiv$FDis)
summary(Divphyto_PD)
rownames(Divphyto_PD) <- NULL

# effect on zoo div model
Traits_zoodiv <- Traits %>%
  select(Buoyancy, Motility, chain, SizeGroup, log_Biovolume)
dist.traits <- gowdis(Traits_zoodiv) #with gower distance#
dbFD_trait_zoodiv <- dbFD(dist.traits, Phyto_PA, corr = "cailliez",
                            calc.FDiv = TRUE, #calc.FGR = TRUE,
                            calc.FRic = TRUE, calc.CWM = FALSE)
save(dbFD_trait_zoodiv, file = 'FD_traits_zoodiv_biomass_261122.RDATA')

load('FD_traits_zoodiv_biomass_261122.RDATA')
par(mfrow=c(2,2))
hist(dbFD_trait_zoodiv$FEve)
hist(dbFD_trait_zoodiv$FDiv) 
hist(dbFD_trait_zoodiv$FDis)
hist(dbFD_trait_zoodiv$RaoQ)

Divphyto_ZD = data.frame(phyto_FEve_ZD = dbFD_trait_zoodiv$FEve,
                         phyto_FDis_ZD = dbFD_trait_zoodiv$FDis)
summary(Divphyto_ZD)
rownames(Divphyto_ZD) <- NULL

# effect on phyto RUE model
Traits_phytoRUE <- Traits %>%
  select(Nfixing, Buoyancy, Motility, chain, Mixotrophy, SizeGroup, log_Biovolume, vmax_nit, vmax_p, silica, fyco)
dist.traits <- gowdis(Traits_phytoRUE) #with gower distance#
dbFD_trait_phytoRUE <- dbFD(dist.traits, Phyto_PA, corr = "cailliez",
                          calc.FDiv = TRUE, #calc.FGR = TRUE,
                          calc.FRic = TRUE, calc.CWM = FALSE)
save(dbFD_trait_phytoRUE, file = 'FD_traits_phytoRUE_biomass_261122.RDATA')

load('FD_traits_phytoRUE_biomass_261122.RDATA')
par(mfrow=c(2,2))
hist(dbFD_trait_phytoRUE$FEve)
hist(dbFD_trait_phytoRUE$FDiv) 
hist(dbFD_trait_phytoRUE$FDis)
hist(dbFD_trait_phytoRUE$RaoQ)

Divphyto_PRUE = data.frame(phyto_FEve_PRUE = dbFD_trait_phytoRUE$FEve,
                           phyto_FDis_PRUE = dbFD_trait_phytoRUE$FDis)
summary(Divphyto_PRUE)
rownames(Divphyto_PRUE) <- NULL

# effect on zoo RUE model
Traits_zooRUE <- Traits %>%
  select(Buoyancy, Motility, chain, SizeGroup, log_Biovolume)
dist.traits <- gowdis(Traits_zooRUE) #with gower distance#
dbFD_trait_zooRUE <- dbFD(dist.traits, Phyto_PA, corr = "cailliez",
                            calc.FDiv = TRUE, #calc.FGR = TRUE,
                            calc.FRic = TRUE, calc.CWM = FALSE)
save(dbFD_trait_zooRUE, file = 'FD_traits_zooRUE_biomass_261122.RDATA')

load('FD_traits_zooRUE_biomass_261122.RDATA')
par(mfrow=c(2,2))
hist(dbFD_trait_zooRUE$FEve)
hist(dbFD_trait_zooRUE$FDiv) 
hist(dbFD_trait_zooRUE$FDis)
hist(dbFD_trait_zooRUE$RaoQ)

Divphyto_ZRUE = data.frame(phyto_FEve_ZRUE = dbFD_trait_zooRUE$FEve,
                           phyto_FDis_ZRUE = dbFD_trait_zooRUE$FDis)
summary(Divphyto_ZRUE)
rownames(Divphyto_ZRUE) <- NULL

#combine with rest of phyto dataset#
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA")
load('filtered_biomass_env_data2.RDATA')
filtered_biomass_env_data3 <- cbind(filtered_biomass_env_data2,Divphyto_PD)
filtered_biomass_env_data3 <- cbind(filtered_biomass_env_data3,Divphyto_ZD)
filtered_biomass_env_data3 <- cbind(filtered_biomass_env_data3,Divphyto_PRUE)
filtered_biomass_env_data3 <- cbind(filtered_biomass_env_data3,Divphyto_ZRUE)

save(filtered_biomass_env_data3, file = 'filtered_biomass_env_data3_261122.RDATA')

#...............................................................................
#################### Cyanobacteria Dominance ###################################
setwd("~/GitHub/PlanktonRUE-Project/Data/Phytoplankton/Phytoplankton_functional_traits/RDATA_and_csv")
Biomass <- read.csv("biomass.csv", header = T, row.names = 1, check.names=FALSE)

#identify cyanobacteria species#
Cyano <- c("Anabaena/Dolichsopsermum", "Aphanizomenon", "Chroococcales/Synechococcales",
           "Nodularia", "Snowella", "Woronichinia", "Eucapsis", "Aphanothece",
           "Planktothrix")

Cyano_Dom <- Biomass %>%
  rowwise() %>%
  mutate(
    cyano_count = sum(c_across(all_of(Cyano)) > 0, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(cyano_count)

setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA")
load('filtered_biomass_env_data3_261122.RDATA')
filtered_biomass_env_data5 <- cbind(filtered_biomass_env_data3,Cyano_Dom)
save(filtered_biomass_env_data5, file = 'filtered_biomass_env_data5_261122.RDATA')

