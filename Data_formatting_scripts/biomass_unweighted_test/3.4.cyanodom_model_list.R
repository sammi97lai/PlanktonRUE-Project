# ===========================================================
# Cyano Dom Model list 
# ===========================================================
model_list <- list(
  
  # ---------------------------------------------------------
  # CYANOBACTERIA DOMINANCE MODELS - zero inflated
  # ---------------------------------------------------------

  list(file = "~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/biomass_unweighted_test/RDATA/BRM_cyanodom_P_261122.RDATA",
       name = "cyanodom_P",
       resp = "cyano_count",
       predictors = c("Temperature", "Salinity", "pH", "TotalNitrogen_unfiltered", "MaxDepth", "daylight_hours"))
)

