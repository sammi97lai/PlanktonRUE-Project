################################################################################
#######################    Plot RUE and diversity   ###############################
################################################################################

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(tidyverse)
library(purrr)
library(broom)

rm(list = ls())
#------------------------------------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/RDATA")
load('plankton_RUE_data8_260916.RDATA')
load("Phytoplankton_data_format.RDATA")

#diversity plot ----------------------------------------------------
# div_metrics <- plankton_RUE_data8 %>%
#   select(
#     DOY,
#     genus_richness,
#     phyto_evenness,
#     phyto_FEve_PD,
#     phyto_FDis_PD,
#     cyano_prop,
#     species_richness,
#     zoo_evenness,
#     zoo_FEve,
#     zoo_FDis
#   )
# 
# phyto_long <- div_metrics %>%
#   pivot_longer(
#     cols = -DOY,
#     names_to = "Diversity_metric",
#     values_to = "Value"
#   ) %>%
#   mutate(
#     Group = if_else(
#       Diversity_metric %in% c(
#         "genus_richness",
#         "phyto_evenness",
#         "phyto_FEve_PD",
#         "phyto_FDis_PD",
#         "cyano_prop"
#       ),
#       "Phytoplankton",
#       "Zooplankton"
#     )
#   ) %>%
#   group_by(Diversity_metric) %>%
#   mutate(Z_score = as.numeric(scale(Value))) %>%
#   ungroup()
# 
# ggplot(
#   phyto_long,
#   aes(
#     x = DOY,
#     y = Z_score,
#     color = Diversity_metric,
#     group = Diversity_metric
#   )
# ) +
#   # geom_point(alpha = 0.35, size = 1.5) +
#   geom_smooth(
#     aes(linetype = Group),
#     method = "loess",
#     se = TRUE,
#     linewidth = 1.2
#   ) +
#   scale_color_manual(
#     values = c(
#       genus_richness = "#278B9AFF",
#       phyto_evenness = "#274637FF",
#       phyto_FEve_PD = "#44A57CFF",
#       phyto_FDis_PD = "#819A7AFF",
#       cyano_prop = "#58A449FF",
#       species_richness = "#403369FF",
#       zoo_evenness = "#9F99B5FF",
#       zoo_FEve = "#5C5992FF",
#       zoo_FDis = "#AE93BEFF"
#     )
#   ) +
#   theme_bw() +
#   labs(
#     x = "Day of Year",
#     y = "Standardized diversity",
#     color = "Diversity metric",
#     linetype = "Group",
#     title = "Seasonal patterns in plankton diversity"
#   ) +
#   theme(
#     panel.grid.minor = element_blank(),
#     legend.position = "right"
#   )

#RUE plot ----------------------------------------------
RUE_metrics <- plankton_RUE_data8 %>%
  select(
    DOY,
    RUE_B_P,
    RUE_B_N,
    RUE_zooplankton
  )

RUE_long <- RUE_metrics %>%
  pivot_longer(
    cols = -DOY,
    names_to = "RUE_metric",
    values_to = "Value"
  ) %>%
  mutate(
    Group = if_else(
      RUE_metric %in% c(
        "RUE_B_P",
        "RUE_B_N"
      ),
      "Phytoplankton",
      "Zooplankton"
    )
  ) %>%
  group_by(RUE_metric) %>%
  mutate(Z_score = as.numeric(scale(Value))) %>%
  ungroup()

RUE_plot <- ggplot(
  RUE_long,
  aes(
    x = DOY,
    y = Z_score,
    color = RUE_metric
  )
) +
  geom_point(alpha = 0.5, size = 1.5) +
  geom_smooth(
    method = "loess",
    se = TRUE,
    linewidth = 0.8
  ) +
  scale_color_manual(
    values = c(
      RUE_B_P = "green4",
      RUE_B_N = "springgreen2",
      RUE_zooplankton = "purple3"
    ),
    labels = c(
      RUE_B_P = "Phytoplankton RUE per P",
      RUE_B_N = "Phytoplankton RUE per N",
      RUE_zooplankton = "RUE Zooplankton"
    )
  ) +
  ylim(-2.5, 5)+
  theme_bw(base_size = 12) +
  labs(
    x = "Day of Year",
    y = "Standardized RUE",
    color = "RUE metric"
  ) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

RUE_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures")
ggsave(filename = "RUE_season.png",
       plot = RUE_plot,
       width = 7.5,
       height =3.5,
       dpi = 300)

#RUE plot for each region -------------------------------------------------
setwd("~/GitHub/PlanktonRUE-Project/Data_formatting_scripts/RDATA")
# Get site information
site_info <- Phytoplankton_data %>%
  select(
    Site_Id,
    HELCOMarea,
    `Coordinates_ EUREF_WGS84_lat`,
    `Coordinates_ EUREF_WGS84_long`
  ) %>%
  distinct()

# Make sure Site_Id has the same format
plankton_RUE_data8$Site_Id <- as.character(plankton_RUE_data8$Site_Id)
site_info$Site_Id <- as.character(site_info$Site_Id)

# Join site information
Data_prep <- plankton_RUE_data8 %>%
  left_join(site_info, by = "Site_Id")

# Assign regions
lat <- Data_prep$`Coordinates_ EUREF_WGS84_lat`
lon <- Data_prep$`Coordinates_ EUREF_WGS84_long`

Data_prep <- Data_prep %>%
  mutate(
    region = case_when(
      lat >= 64 ~ "Bothnian Bay",
      lat >= 61 & lat < 64 ~ "Bothnian Sea",
      lon >= 24 & lat < 61.5 ~ "Gulf of Finland",
      lat < 61.5 & lon < 24 ~ "Baltic Proper",
      TRUE ~ NA_character_
    )
  )

# Check observations per region
Data_prep %>%
  count(region)

RUE_metrics_region <- Data_prep %>%
  select(
    DOY,
    Site_Id,
    region,
    RUE_B_P,
    RUE_B_N,
    RUE_zooplankton
  )

RUE_long_region <- RUE_metrics_region %>%
  pivot_longer(
    cols = c(RUE_B_P, RUE_B_N, RUE_zooplankton),
    names_to = "RUE_metric",
    values_to = "Value"
  ) %>%
  filter(!is.na(region)) %>%
  group_by(RUE_metric) %>%
  mutate(
    Z_score = as.numeric(scale(Value))
  ) %>%
  ungroup()

# Keep order of regions
RUE_long_region$region <- factor(RUE_long_region$region, levels = c("Bothnian Bay", "Bothnian Sea",
                                                                "Gulf of Finland", "Baltic Proper"))


# Fit models for each region and metric
model_comparison <- RUE_long_region %>%
  filter(!is.na(Z_score), !is.na(DOY)) %>%
  group_by(region, RUE_metric) %>%
  group_modify(~ {
    
    data <- .x
    
    # Fit different polynomial models
    models <- list(
      linear = lm(Z_score ~ DOY, data = data),
      quadratic = lm(Z_score ~ poly(DOY, 2), data = data),
      cubic = lm(Z_score ~ poly(DOY, 3), data = data),
      quartic = lm(Z_score ~ poly(DOY, 4), data = data)
    )
    
    tibble(
      Model = names(models),
      AIC = map_dbl(models, AIC),
      R2 = map_dbl(models, ~ summary(.x)$r.squared)
    )
  }) %>%
  ungroup()

# Select model with lowest AIC
best_models <- model_comparison %>%
  group_by(region, RUE_metric) %>%
  slice_min(AIC, n = 1, with_ties = FALSE) %>%
  ungroup()

best_models

# Function to fit the selected model
fit_selected_model <- function(data, model_type) {
  
  formula <- switch(
    model_type,
    linear = Z_score ~ DOY,
    quadratic = Z_score ~ poly(DOY, 2),
    cubic = Z_score ~ poly(DOY, 3),
    quartic = Z_score ~ poly(DOY, 4)
  )
  
  lm(formula, data = data)
}

# Generate predictions for each region and metric
RUE_predictions <- RUE_long_region %>%
  filter(!is.na(Z_score), !is.na(DOY)) %>%
  group_by(region, RUE_metric) %>%
  group_modify(~ {
    
    # Identify the selected model
    selected_model <- best_models %>%
      filter(
        region == .y$region,
        RUE_metric == .y$RUE_metric
      ) %>%
      pull(Model)
    
    # Fit model
    model <- fit_selected_model(.x, selected_model)
    
    # Prediction data
    new_data <- data.frame(
      DOY = seq(
        min(.x$DOY),
        max(.x$DOY),
        length.out = 200
      )
    )
    
    predictions <- predict(
      model,
      newdata = new_data,
      interval = "confidence"
    )
    
    bind_cols(
      new_data,
      as.data.frame(predictions)
    )
  }) %>%
  ungroup()

RUE_region_plot <- ggplot() +
  
  # Original observations
  geom_point(
    data = RUE_long_region,
    aes(
      x = DOY,
      y = Z_score,
      color = RUE_metric
    ),
    alpha = 0.4,
    size = 1.3
  ) +
  
  # Confidence intervals
  geom_ribbon(
    data = RUE_predictions,
    aes(
      x = DOY,
      ymin = lwr,
      ymax = upr,
      fill = RUE_metric,
      group = RUE_metric
    ),
    alpha = 0.15,
    color = NA
  ) +
  
  # Selected model fits
  geom_line(
    data = RUE_predictions,
    aes(
      x = DOY,
      y = fit,
      color = RUE_metric,
      group = RUE_metric
    ),
    linewidth = 1.1
  ) +
  
  scale_color_manual(
    values = c(
      RUE_B_P = "green4",
      RUE_B_N = "springgreen2",
      RUE_zooplankton = "purple3"
    ),
    labels = c(
      RUE_B_P = "Phytoplankton RUE per P",
      RUE_B_N = "Phytoplankton RUE per N",
      RUE_zooplankton = "RUE Zooplankton"
    )
  ) +
  
  scale_fill_manual(
    values = c(
      RUE_B_P = "green4",
      RUE_B_N = "springgreen2",
      RUE_zooplankton = "purple3"
    ),
    guide = "none"
  ) +
  
  facet_wrap(
    ~ region,
    ncol = 1
  ) +
  
  coord_cartesian(ylim = c(-2.5, 5)) +
  
  theme_bw(base_size = 12) +
  
  labs(
    x = "Day of Year",
    y = "Standardized RUE",
    color = "RUE metric"
  ) +
  
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

RUE_region_plot

setwd("~/GitHub/PlanktonRUE-Project/Figures")
ggsave(filename = "RUE_season_region.png",
       plot = RUE_region_plot,
       width = 5.5,
       height =8,
       dpi = 300)
