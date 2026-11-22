# ===========================================================
# Phytoplankton RUE Model list 
# ===========================================================
model_list <- list(
  #PHYTOPLANKTON RUE MODELS WITH CYANO DOM
  # ---------------------------------------------------------
  # PHYTOPLANKTON RUE WITH PHOSPHORUS MODELS WITH CYANO DOM
  # ---------------------------------------------------------
  
  list(file = "~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA/BRM_phytoRUEP_CD_PI_261122_All.RDATA",
       name = "phytoRUEP_CD_PI",
       resp = "log_RUE_B_P",
       predictors = c("Temperature", "Salinity", "pH", "TotalNitrogen_unfiltered", 
                      "genus_richness", "phyto_FEve_PRUE", "phyto_FDis_PRUE", "cyano_count", 
                      "species_richness","zoo_FEve", "zoo_FDis", 
                      "genus_richness:Temperature", "genus_richness:Salinity",
                      "genus_richness:TotalNitrogen_unfiltered",
                      "phyto_FEve_PRUE:Temperature", "phyto_FEve_PRUE:Salinity", "phyto_FEve_PRUE:TotalNitrogen_unfiltered", 
                      "phyto_FDis_PRUE:Temperature", "phyto_FDis_PRUE:Salinity", "phyto_FDis_PRUE:TotalNitrogen_unfiltered", 
                      "cyano_count:Temperature", "cyano_count:Salinity",
                      "cyano_count:TotalNitrogen_unfiltered",
                      "species_richness:Temperature", "species_richness:Salinity",
                      "species_richness:TotalNitrogen_unfiltered",
                      "zoo_FEve:Temperature", "zoo_FEve:Salinity", 
                      "zoo_FEve:TotalNitrogen_unfiltered", 
                      "zoo_FDis:Temperature", "zoo_FDis:Salinity", 
                      "zoo_FDis:TotalNitrogen_unfiltered", 
                      "MaxDepth", "daylight_hours")),
  
  # ---------------------------------------------------------
  # PHYTOPLANKTON RUE WITH NITROGEN MODELS WITH CYANO DOM
  # ---------------------------------------------------------
  
  list(file = "~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA/BRM_phytoRUEN_CD_PI_261122_All.RDATA",
       name = "phytoRUEN_CD_PI",
       resp = "log_RUE_B_N",
       predictors = c("Temperature", "Salinity", "pH", "TotalNitrogen_unfiltered", 
                      "genus_richness", "phyto_FEve_PRUE", "phyto_FDis_PRUE", "cyano_count", 
                      "species_richness","zoo_FEve", "zoo_FDis", 
                      "genus_richness:Temperature", "genus_richness:Salinity",
                      "genus_richness:TotalNitrogen_unfiltered",
                      "phyto_FEve_PRUE:Temperature", "phyto_FEve_PRUE:Salinity", "phyto_FEve_PRUE:TotalNitrogen_unfiltered", 
                      "phyto_FDis_PRUE:Temperature", "phyto_FDis_PRUE:Salinity", "phyto_FDis_PRUE:TotalNitrogen_unfiltered", 
                      "cyano_count:Temperature", "cyano_count:Salinity",
                      "cyano_count:TotalNitrogen_unfiltered",
                      "species_richness:Temperature", "species_richness:Salinity",
                      "species_richness:TotalNitrogen_unfiltered",
                      "zoo_FEve:Temperature", "zoo_FEve:Salinity", 
                      "zoo_FEve:TotalNitrogen_unfiltered", 
                      "zoo_FDis:Temperature", "zoo_FDis:Salinity", 
                      "zoo_FDis:TotalNitrogen_unfiltered", 
                      "MaxDepth", "daylight_hours"))
)
