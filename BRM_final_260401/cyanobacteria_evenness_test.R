################################################################################
#############    Taxonomic Evenness vs Cyanobacteria Dominance   ###############
################################################################################

library(dplyr)
library(tidyr)
library(ggplot2)
library(mgcv)

rm(list = ls())
#------------------------------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/RDATA")
load('plankton_RUE_data8_260916.RDATA')

# Pearson correlation
cor.test(
  plankton_RUE_data8$phyto_evenness,
  plankton_RUE_data8$cyano_prop,
  method = "pearson"
)

# Spearman correlation
cor.test(
  plankton_RUE_data8$phyto_evenness,
  plankton_RUE_data8$cyano_prop,
  method = "spearman"
)

model <- lm(phyto_evenness ~ cyano_prop,
            data = plankton_RUE_data8)

summary(model)

gam_model <- gam(
  phyto_evenness ~ s(cyano_prop, k = 5),
  data = plankton_RUE_data8,
  method = "REML"
)

summary(gam_model)

ggplot(plankton_RUE_data8, 
       aes(x = cyano_prop, y = phyto_evenness)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "loess", se = TRUE, color = "red") +
  theme_classic() +
  labs(
    x = "Cyanobacterial proportion",
    y = "Phytoplankton evenness",
    title = "Relationship between cyanobacterial dominance and phytoplankton evenness"
  )
