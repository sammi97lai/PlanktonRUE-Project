#################################################################################
####################### Conditional effect plots ###############################
################################################################################

library(dplyr)
library(tidyr)
library(brms)
library(ggplot2)
library(ggpubr)
library(patchwork)
library(ragg)

rm(list = ls())

setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/RDATA")
load("plankton_RUE_data8_260916.RDATA")

original_data <- plankton_RUE_data8

setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")

#ID scaled variables ------------------------------------------------
# Variables standardized in plankton_RUE_data_scaled
scaled_abiotic <- c(
  "Temperature", "Salinity", "pH",
  "TotalNitrogen_unfiltered", "MaxDepth",
  "Zooplankton_MaxDepth", "daylight_hours"
)

# Additional variables standardized in plankton_RUE_data_scaled_Zdiv
scaled_Zdiv <- c(
  "genus_richness", "phyto_evenness",
  "phyto_FEve_ZD", "phyto_FDis_ZD",
  "cyano_prop"
)

#plotting ce function ----------------------------------------------
plot_ce_simple <- function(var, model, resp = NULL,
                           xlab = var,
                           ylab = resp,
                           title = var,
                           legend_title = NULL,
                           scaled_vars = scaled_abiotic) {
  
  ce <- conditional_effects(model, effects = var, resp = resp)
  p <- plot(ce, plot = FALSE)[[1]]
  
  # Back-transform x-axis if predictor was standardized
  if (var %in% scaled_vars) {
    
    mean_x <- mean(original_data[[var]], na.rm = TRUE)
    sd_x <- sd(original_data[[var]], na.rm = TRUE)
    
    p <- p +
      scale_x_continuous(
        labels = function(x) round(x * sd_x + mean_x, 2)
      )
  }
  
  is_interaction <- grepl(":", var)
  
  rawdat <- model$data
  
  if (!is.null(resp)) {
    rawdat <- rawdat[!is.na(rawdat[[resp]]), ]
  }
  
  set.seed(123)
  rawdat <- rawdat[sample(nrow(rawdat),
                          min(5000, nrow(rawdat))), ]
  
  group_color <- get_group_color(var)
  
  if (!is_interaction && var %in% names(rawdat)) {
    p <- p +
      geom_point(
        data = rawdat,
        aes(x = .data[[var]], y = .data[[resp]]),
        inherit.aes = FALSE,
        color = "black",
        alpha = 0.3
      )
  }
  
  if (!is.null(legend_title)) {
    p <- p +
      labs(colour = legend_title,
           fill = legend_title)
  }
  
  p <- p +
    labs(
      title = gsub(":", " × ", title),
      x = xlab,
      y = ylab
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(color = group_color,
                                face = "bold"),
      axis.title = element_text(color = group_color)
    )
  
  return(p)
}

abiotic_vars <- c("Temperature", "Salinity", "pH", "TotalNitrogen_unfiltered", "MaxDepth", 
                  "Zooplankton_MaxDepth", "DOY", "daylight_hours")
phyto_vars <- c("genus_richness", "phyto_evenness", "phyto_FEve_ZD", "phyto_FDis_ZD", "phyto_FEve_PRUE", 
                "phyto_FDis_PRUE", "phyto_FEve_ZRUE", "phyto_FDis_ZRUE", "cyano_prop",
                "genus_richness:Temperature", "genus_richness:Salinity", "genus_richness:TotalNitrogen_unfiltered",
                "phyto_evenness:Temperature", "phyto_evenness:Salinity", "phyto_evenness:TotalNitrogen_unfiltered",
                "phyto_FEve_PRUE:Temperature", "phyto_FEve_PRUE:Salinity",  "phyto_FEve_PRUE:TotalNitrogen_unfiltered", 
                "phyto_FDis_PRUE:Temperature", "phyto_FDis_PRUE:Salinity",  "phyto_FDis_PRUE:TotalNitrogen_unfiltered",
                "phyto_FEve_ZRUE:Temperature", "phyto_FEve_ZRUE:Salinity",  "phyto_FEve_ZRUE:TotalNitrogen_unfiltered", 
                "phyto_FDis_ZRUE:Temperature", "phyto_FDis_ZRUE:Salinity",  "phyto_FDis_ZRUE:TotalNitrogen_unfiltered",
                "cyano_prop:Temperature", "cyano_prop:Salinity", "cyano_prop:TotalNitrogen_unfiltered")
zoo_vars <- c("species_richness", "zoo_evenness", "zoo_FEve", "zoo_FDis",
              "species_richness:Temperature", "species_richness:Salinity", "species_richness:TotalNitrogen_unfiltered",
              "zoo_evenness:Temperature", "zoo_evenness:Salinity", "zoo_evenness:TotalNitrogen_unfiltered",
              "zoo_FEve:Temperature", "zoo_FEve:Salinity", "zoo_FEve:TotalNitrogen_unfiltered",
              "zoo_FDis:Temperature", "zoo_FDis:Salinity", "zoo_FDis:TotalNitrogen_unfiltered")

group_colors <- c(
  "Abiotic" = "#1f78b4",               
  "Phytoplankton diversity" = "#33a02c", 
  "Zooplankton diversity" = "darkorchid1"    
)

get_group_color <- function(var) {
  if (var %in% abiotic_vars) return(group_colors["Abiotic"])
  if (var %in% phyto_vars) return(group_colors["Phytoplankton diversity"])
  if (var %in% zoo_vars) return(group_colors["Zooplankton diversity"])
  return("grey50")
}

#Phyto genus richness #--------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_phyto_GD_P_260916.RDATA")

p1 <- plot_ce_simple("Temperature", model, "genus_richness", xlab = "Temperature", 
                     ylab = "Phytoplankton Genus Richness", title = "Temperature", scaled_vars = scaled_abiotic)
p2 <- plot_ce_simple("Salinity", model, "genus_richness", xlab = "Salinity", 
                     ylab = "Phytoplankton Genus Richness", title = "Salinity", scaled_vars = scaled_abiotic)
p3 <- plot_ce_simple("pH", model, "genus_richness",xlab = "pH", 
                     ylab = "Phytoplankton Genus Richness", title = "pH", scaled_vars = scaled_abiotic)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "genus_richness",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Phytoplankton Genus Richness", title = "Nitrogen concentrations", scaled_vars = scaled_abiotic)
p5 <- plot_ce_simple("MaxDepth", model, "genus_richness", xlab = "Depth", 
                     ylab = "Phytoplankton Genus Richness", title = "Depth", scaled_vars = scaled_abiotic)
p6 <- plot_ce_simple("daylight_hours", model, "genus_richness", xlab = "Daylight Hours", 
                     ylab = "Phytoplankton Genus Richness", title = "Daylight Hours", scaled_vars = scaled_abiotic)

combined_plot <- wrap_plots(
  p1, p2, p3, p4,
  p5, p6,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Phyto_Genus_Richness.png", 
       plot = combined_plot, width = 20, height = 8, dpi = 300, device = ragg::agg_png)

#Phyto shannon evenness #--------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_phyto_SE_P_260916.RDATA")

p1 <- plot_ce_simple("Temperature", model, "phyto_evenness", xlab = "Temperature", 
                     ylab = "Phytoplankton Evenness", title = "Temperature", scaled_vars = scaled_abiotic)
p2 <- plot_ce_simple("Salinity", model, "phyto_evenness", xlab = "Salinity", 
                     ylab = "Phytoplankton Evenness", title = "Salinity", scaled_vars = scaled_abiotic)
p3 <- plot_ce_simple("pH", model, "phyto_evenness",xlab = "pH", 
                     ylab = "Phytoplankton Evenness", title = "pH", scaled_vars = scaled_abiotic)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "phyto_evenness",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Phytoplankton Evenness", title = "Nitrogen concentrations", scaled_vars = scaled_abiotic)
p5 <- plot_ce_simple("MaxDepth", model, "phyto_evenness", xlab = "Depth", 
                      ylab = "Phytoplankton Evenness", title = "Depth", scaled_vars = scaled_abiotic)
p6 <- plot_ce_simple("daylight_hours", model, "phyto_evenness", xlab = "Daylight Hours", 
                      ylab = "Phytoplankton Evenness", title = "Daylight Hours", scaled_vars = scaled_abiotic)

combined_plot <- wrap_plots(
  p1, p2, p3, p4,
  p5, p6,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Phyto_SE.png", 
       plot = combined_plot, width = 20, height = 8, dpi = 300, device = ragg::agg_png)

#Phyto FEve #-----------------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_phyto_FEve_P_260916.RDATA")

p1 <- plot_ce_simple("Temperature", model, "phyto_FEve_PD", xlab = "Temperature", 
                     ylab = "Phytoplankton FEve", title = "Temperature", scaled_vars = scaled_abiotic)
p2 <- plot_ce_simple("Salinity", model, "phyto_FEve_PD", xlab = "Salinity", 
                     ylab = "Phytoplankton FEve", title = "Salinity", scaled_vars = scaled_abiotic)
p3 <- plot_ce_simple("pH", model, "phyto_FEve_PD",xlab = "pH", 
                     ylab = "Phytoplankton FEve", title = "pH", scaled_vars = scaled_abiotic)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "phyto_FEve_PD",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Phytoplankton FEve", title = "Nitrogen concentrations", scaled_vars = scaled_abiotic)
p5 <- plot_ce_simple("MaxDepth", model, "phyto_FEve_PD", xlab = "Depth", 
                     ylab = "Phytoplankton FEve", title = "Depth", scaled_vars = scaled_abiotic)
p6 <- plot_ce_simple("daylight_hours", model, "phyto_FEve_PD", xlab = "Daylight Hours", 
                     ylab = "Phytoplankton FEve", title = "Daylight Hours", scaled_vars = scaled_abiotic)

combined_plot <- wrap_plots(
  p1, p2, p3, p4,
  p5, p6,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Phyto_FEve.png", 
       plot = combined_plot, width = 20, height = 8, dpi = 300, device = ragg::agg_png)

#Phyto FDis #-----------------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_phyto_FDis_P_260916.RDATA")

p1 <- plot_ce_simple("Temperature", model, "phyto_FDis_PD", xlab = "Temperature", 
                     ylab = "Phytoplankton FDis", title = "Temperature", scaled_vars = scaled_abiotic)
p2 <- plot_ce_simple("Salinity", model, "phyto_FDis_PD", xlab = "Salinity", 
                     ylab = "Phytoplankton FDis", title = "Salinity", scaled_vars = scaled_abiotic)
p3 <- plot_ce_simple("pH", model, "phyto_FDis_PD",xlab = "pH", 
                     ylab = "Phytoplankton FDis", title = "pH", scaled_vars = scaled_abiotic)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "phyto_FDis_PD",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Phytoplankton FDis", title = "Nitrogen concentrations", scaled_vars = scaled_abiotic)
p5 <- plot_ce_simple("MaxDepth", model, "phyto_FDis_PD", xlab = "Depth", 
                     ylab = "Phytoplankton FDis", title = "Depth", scaled_vars = scaled_abiotic)
p6 <- plot_ce_simple("daylight_hours", model, "phyto_FDis_PD", xlab = "Daylight Hours", 
                     ylab = "Phytoplankton FDis", title = "Daylight Hours", scaled_vars = scaled_abiotic)

combined_plot <- wrap_plots(
  p1, p2, p3, p4,
  p5, p6,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Phyto_FDis.png", 
       plot = combined_plot, width = 20, height = 8, dpi = 300, device = ragg::agg_png)

#Cyanobacteria Dominance #------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_cyanodom_P_261009_z.RDATA")

p1 <- plot_ce_simple("Temperature", model, "cyano_prop", xlab = "Temperature", 
                     ylab = "Cyanobacteria Dominance", title = "Temperature", scaled_vars = scaled_abiotic)
p2 <- plot_ce_simple("Salinity", model, "cyano_prop", xlab = "Salinity", 
                     ylab = "Cyanobacteria Dominance", title = "Salinity", scaled_vars = scaled_abiotic)
p3 <- plot_ce_simple("pH", model, "cyano_prop",xlab = "pH", 
                     ylab = "Cyanobacteria Dominance", title = "pH", scaled_vars = scaled_abiotic)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "cyano_prop",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Cyanobacteria Dominance", title = "Nitrogen concentrations", scaled_vars = scaled_abiotic)
p5 <- plot_ce_simple("MaxDepth", model, "cyano_prop", xlab = "Depth", 
                     ylab = "Cyanobacteria Dominance", title = "Depth", scaled_vars = scaled_abiotic)
p6 <- plot_ce_simple("daylight_hours", model, "cyano_prop", xlab = "Daylight Hours", 
                     ylab = "Cyanobacteria Dominance", title = "Daylight Hours", scaled_vars = scaled_abiotic)

combined_plot <- wrap_plots(
  p1, p2, p3, p4, 
  p5, p6,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Phyto_CD.png", 
       plot = combined_plot, width = 20, height = 8, dpi = 300, device = ragg::agg_png)

#Zooplankton Species Richness #------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_zoo_SR_CD_P_261013_All.RDATA")

p1 <- plot_ce_simple("Temperature", model, "species_richness", xlab = "Temperature", 
                     ylab = "Zooplankton Species Richness", title = "Temperature", scaled_vars = scaled_Zdiv)
p2 <- plot_ce_simple("Salinity", model, "species_richness", xlab = "Salinity", 
                     ylab = "Zooplankton Species Richness", title = "Salinity", scaled_vars = scaled_Zdiv)
p3 <- plot_ce_simple("pH", model, "species_richness",xlab = "pH", 
                     ylab = "Zooplankton Species Richness", title = "pH", scaled_vars = scaled_Zdiv)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "species_richness",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Zooplankton Species Richness", title = "Nitrogen concentrations", scaled_vars = scaled_Zdiv)
p5 <- plot_ce_simple("genus_richness", model, "species_richness", 
                     xlab = "Phytoplankton Genus Richness", ylab = "Zooplankton Species Richness", 
                     title = "Phytoplankton Genus Richness", scaled_vars = scaled_Zdiv)
p6 <- plot_ce_simple("phyto_evenness", model, "species_richness", 
                     xlab = "Phytoplankton Evenness", ylab = "Zooplankton Species Richness", 
                     title = "Phytoplankton Evenness", scaled_vars = scaled_Zdiv)
p7 <- plot_ce_simple("phyto_FEve_ZD", model, "species_richness", xlab = "Phytoplankton FEve", 
                     ylab = "Zooplankton Species Richness", title = "Phytoplankton FEve", scaled_vars = scaled_Zdiv)
p8 <- plot_ce_simple("phyto_FDis_ZD", model, "species_richness", xlab = "Phytoplankton FDis", 
                     ylab = "Zooplankton Species Richness", title = "Phytoplankton FDis", scaled_vars = scaled_Zdiv)
p9 <- plot_ce_simple("cyano_prop", model, "species_richness", xlab = "Cyanobacteria Dominance", 
                     ylab = "Zooplankton Species Richness", title = "Cyanobacteria Dominance", scaled_vars = scaled_Zdiv)
p10 <- plot_ce_simple("Zooplankton_MaxDepth", model, "species_richness", xlab = "Depth", 
                     ylab = "Zooplankton Species Richness", title = "Depth", scaled_vars = scaled_Zdiv)
p11 <- plot_ce_simple("daylight_hours", model, "species_richness", xlab = "Daylight Hours", 
                      ylab = "Zooplankton Species Richness", title = "Daylight Hours", scaled_vars = scaled_Zdiv)

combined_plot <- wrap_plots(
  p1, p2, p3, p4, 
  p5, p6, p7, p8, 
  p9, p10, p11,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Zoo_Species_Richness.png", 
       plot = combined_plot, width = 20, height = 10, dpi = 300, device = ragg::agg_png)

#Zooplankton Shannon Evennesss #------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_zoo_SE_CD_P_261013_All.RDATA")

p1 <- plot_ce_simple("Temperature", model, "zoo_evenness", xlab = "Temperature", 
                     ylab = "Zooplankton Evenness", title = "Temperature", scaled_vars = scaled_Zdiv)
p2 <- plot_ce_simple("Salinity", model, "zoo_evenness", xlab = "Salinity", 
                     ylab = "Zooplankton Evenness", title = "Salinity", scaled_vars = scaled_Zdiv)
p3 <- plot_ce_simple("pH", model, "zoo_evenness",xlab = "pH", 
                     ylab = "Zooplankton Evenness", title = "pH", scaled_vars = scaled_Zdiv)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "zoo_evenness",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Zooplankton Evenness", title = "Nitrogen concentrations", scaled_vars = scaled_Zdiv)
p5 <- plot_ce_simple("genus_richness", model, "zoo_evenness", 
                     xlab = "Phytoplankton Genus Richness", ylab = "Zooplankton Evenness", 
                     title = "Phytoplankton Genus Richness", scaled_vars = scaled_Zdiv)
p6 <- plot_ce_simple("phyto_evenness", model, "zoo_evenness", 
                     xlab = "Phytoplankton Evenness", ylab = "Zooplankton Evenness", 
                     title = "Phytoplankton Evenness", scaled_vars = scaled_Zdiv)
p7 <- plot_ce_simple("phyto_FEve_ZD", model, "zoo_evenness", xlab = "Phytoplankton FEve", 
                     ylab = "Zooplankton Evenness", title = "Phytoplankton FEve", scaled_vars = scaled_Zdiv)
p8 <- plot_ce_simple("phyto_FDis_ZD", model, "zoo_evenness", xlab = "Phytoplankton FDis", 
                     ylab = "Zooplankton Evenness", title = "Phytoplankton FDis", scaled_vars = scaled_Zdiv)
p9 <- plot_ce_simple("cyano_prop", model, "zoo_evenness", xlab = "Cyanobacteria Dominance", 
                     ylab = "Zooplankton Evenness", title = "Cyanobacteria Dominance", scaled_vars = scaled_Zdiv)
p10 <- plot_ce_simple("Zooplankton_MaxDepth", model, "zoo_evenness", xlab = "Depth", 
                     ylab = "Zooplankton Evenness", title = "Depth", scaled_vars = scaled_Zdiv)
p11 <- plot_ce_simple("daylight_hours", model, "zoo_evenness", xlab = "Daylight Hours", 
                     ylab = "Zooplankton Evenness", title = "Daylight Hours", scaled_vars = scaled_Zdiv)

combined_plot <- wrap_plots(
  p1, p2, p3, p4, 
  p5, p6, p7, p8, 
  p9, p10, p11,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Zoo_SE.png", 
       plot = combined_plot, width = 20, height = 10, dpi = 300, device = ragg::agg_png)

#Zooplankton FEve #-------------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_zoo_FE_CD_P_261013_All.RDATA")

p1 <- plot_ce_simple("Temperature", model, "zoo_FEve", xlab = "Temperature", 
                     ylab = "Zooplankton FEve", title = "Temperature", scaled_vars = scaled_Zdiv)
p2 <- plot_ce_simple("Salinity", model, "zoo_FEve", xlab = "Salinity", 
                     ylab = "Zooplankton FEve", title = "Salinity", scaled_vars = scaled_Zdiv)
p3 <- plot_ce_simple("pH", model, "zoo_FEve",xlab = "pH", 
                     ylab = "Zooplankton FEve", title = "pH", scaled_vars = scaled_Zdiv)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "zoo_FEve",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Zooplankton FEve", title = "Nitrogen concentrations", scaled_vars = scaled_Zdiv)
p5 <- plot_ce_simple("genus_richness", model, "zoo_FEve", 
                     xlab = "Phytoplankton Genus Richness", ylab = "Zooplankton FEve", 
                     title = "Phytoplankton Genus Richness", scaled_vars = scaled_Zdiv)
p6 <- plot_ce_simple("phyto_evenness", model, "zoo_FEve", 
                     xlab = "Phytoplankton Evenness", ylab = "Zooplankton FEve", 
                     title = "Phytoplankton Evenness", scaled_vars = scaled_Zdiv)
p7 <- plot_ce_simple("phyto_FEve_ZD", model, "zoo_FEve", xlab = "Phytoplankton FEve", 
                     ylab = "Zooplankton FEve", title = "Phytoplankton FEve", scaled_vars = scaled_Zdiv)
p8 <- plot_ce_simple("phyto_FDis_ZD", model, "zoo_FEve", xlab = "Phytoplankton FDis", 
                     ylab = "Zooplankton FEve", title = "Phytoplankton FDis", scaled_vars = scaled_Zdiv)
p9 <- plot_ce_simple("cyano_prop", model, "zoo_FEve", xlab = "Cyanobacteria Dominance", 
                     ylab = "Zooplankton FEve", title = "Cyanobacteria Dominance", scaled_vars = scaled_Zdiv)
p10 <- plot_ce_simple("Zooplankton_MaxDepth", model, "zoo_FEve", xlab = "Depth", 
                     ylab = "Zooplankton FEve", title = "Depth", scaled_vars = scaled_Zdiv)
p11 <- plot_ce_simple("daylight_hours", model, "zoo_FEve", xlab = "Daylight Hours", 
                      ylab = "Zooplankton FEve", title = "Daylight Hours", scaled_vars = scaled_Zdiv)

combined_plot <- wrap_plots(
  p1, p2, p3, p4, 
  p5, p6, p7, p8, 
  p9, p10, p11,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Zoo_FEve.png", 
       plot = combined_plot, width = 20, height = 10, dpi = 300, device = ragg::agg_png)

#Zooplankton FDis #-------------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/BRM_final_260401/RDATA")
load("BRM_zoo_FD_CD_P_261013_All.RDATA")

p1 <- plot_ce_simple("Temperature", model, "zoo_FDis", xlab = "Temperature", 
                     ylab = "Zooplankton FDis", title = "Temperature", scaled_vars = scaled_Zdiv)
p2 <- plot_ce_simple("Salinity", model, "zoo_FDis", xlab = "Salinity", 
                     ylab = "Zooplankton FDis", title = "Salinity", scaled_vars = scaled_Zdiv)
p3 <- plot_ce_simple("pH", model, "zoo_FDis",xlab = "pH", 
                     ylab = "Zooplankton FDis", title = "pH", scaled_vars = scaled_Zdiv)
p4 <- plot_ce_simple("TotalNitrogen_unfiltered", model, "zoo_FDis",
                     xlab = "Nitrogen concentrations", 
                     ylab = "Zooplankton FDis", title = "Nitrogen concentrations", scaled_vars = scaled_Zdiv)
p5 <- plot_ce_simple("genus_richness", model, "zoo_FDis", 
                     xlab = "Phytoplankton Genus Richness", ylab = "Zooplankton FDis", 
                     title = "Phytoplankton Genus Richness", scaled_vars = scaled_Zdiv)
p6 <- plot_ce_simple("phyto_evenness", model, "zoo_FDis", 
                     xlab = "Phytoplankton Evenness", ylab = "Zooplankton FDis", 
                     title = "Phytoplankton Evenness", scaled_vars = scaled_Zdiv)
p7 <- plot_ce_simple("phyto_FEve_ZD", model, "zoo_FDis", xlab = "Phytoplankton FEve", 
                     ylab = "Zooplankton FDis", title = "Phytoplankton FEve", scaled_vars = scaled_Zdiv)
p8 <- plot_ce_simple("phyto_FDis_ZD", model, "zoo_FDis", xlab = "Phytoplankton FDis", 
                     ylab = "Zooplankton FDis", title = "Phytoplankton FDis", scaled_vars = scaled_Zdiv)
p9 <- plot_ce_simple("cyano_prop", model, "zoo_FDis", xlab = "Cyanobacteria Dominance", 
                     ylab = "Zooplankton FDis", title = "Cyanobacteria Dominance", scaled_vars = scaled_Zdiv)
p10 <- plot_ce_simple("Zooplankton_MaxDepth", model, "zoo_FDis", xlab = "Depth", 
                     ylab = "Zooplankton FDis", title = "Depth", scaled_vars = scaled_Zdiv)
p11 <- plot_ce_simple("daylight_hours", model, "zoo_FDis", xlab = "Daylight Hours", 
                      ylab = "Zooplankton FDis", title = "Daylight Hours", scaled_vars = scaled_Zdiv)

combined_plot <- wrap_plots(
  p1, p2, p3, p4, 
  p5, p6, p7, p8, 
  p9, p10, p11,
  
  ncol = 4
)

combined_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures/CE_plots")
ggsave("CE_Zoo_FDis.png", 
       plot = combined_plot, width = 20, height = 10, dpi = 300, device = ragg::agg_png)
