# ============================================================
# 06. LAO PDR: VARIOGRAMS AND ORDINARY KRIGING (ICL-ILRI)
# ============================================================
# Provenance: ADAPTED from the ICL-ILRI T. solium risk-mapping
#   framework of Ngwili et al. (2023), Int J Infect Dis
#   129:274-84, doi:10.1016/j.ijid.2023.02.001, applied here
#   to Lao PDR village-level census data (original setting:
#   Uganda DHS).
#
# DEPENDENCY: this script uses create_grid_and_geodata_sf()
#   from the ICL-ILRI authors' published workflow
#   ("Malawi_TS_PCCriskmapping_Functions.R"). Obtain the
#   authors' function file (see README) and place it in
#   external/ before running.
#
# Key adaptations from the original ICL-ILRI implementation:
#   * Input: Lao PDR 2011 Agricultural Census (pig ownership)
#     and 2015 Population & Housing Census (sanitation,
#     poverty) at village level.
#   * Candidate spherical/exponential/Gaussian variogram
#     models fitted per risk factor and compared by SSE;
#     the lowest-SSE (exponential) model used for kriging.
#   * Kriging neighbourhoods (nmax) chosen from the median
#     number of observations within each factor's effective
#     range (3 x exponential range parameter).
# ============================================================

source("external/Malawi_TS_PCCriskmapping_Functions.R")


library(sf)
library(dplyr)
library(terra)
library(gstat)
library(ggplot2)

lao_final = readRDS("data/lao_final.rds")
# Use Lao 2015 village polygons as admin boundary
admin_lao <- lao_final

# Create centroids for kriging points
lao_points <- st_centroid(lao_final)

# Add coordinate columns
lao_points <- lao_points %>%
  mutate(
    x = st_coordinates(.)[, 1],
    y = st_coordinates(.)[, 2],
    wc2 = sanitation_risk,
    w2 = poverty_prop,
    pig_prop = pig_owning_household_prop
  ) %>%
  filter(
    !is.na(wc2),
    !is.na(w2),
    !is.na(pig_prop)
  )

# Create grid
Grid_sf_out <- create_grid_and_geodata_sf(
  spatial_obj = admin_lao,
  cellsize = 1000,      # CRS is metres, so 1000 = 1 km grid
  x_coord = "x",
  y_coord = "y",
  geo_dat = lao_points
)

grid_sf <- Grid_sf_out$grid_sf
geodata_obj_sf <- Grid_sf_out$geodata_obj_sf

# ============================================================
# VARIOGRAM MODEL COMPARISON FOR ICL–ILRI LAO PDR
# Sanitation, pig ownership and poverty
# ============================================================

library(sf)
library(dplyr)
library(gstat)
library(ggplot2)
library(tidyr)

# ============================================================
# 1. CALCULATE EMPIRICAL VARIOGRAMS
# ============================================================

v_san <- gstat::variogram(
  wc2 ~ 1,
  data = geodata_obj_sf
)

v_pig <- gstat::variogram(
  pig_prop ~ 1,
  data = geodata_obj_sf
)

v_pov <- gstat::variogram(
  w2 ~ 1,
  data = geodata_obj_sf
)

# Check
head(v_san)
head(v_pig)
head(v_pov)

# ============================================================
# 2. FUNCTION TO FIT CANDIDATE VARIOGRAM MODELS
# ============================================================

fit_variogram_models <- function(empirical_variogram) {
  
  sph <- gstat::fit.variogram(
    empirical_variogram,
    gstat::vgm(model = "Sph")
  )
  
  exp <- gstat::fit.variogram(
    empirical_variogram,
    gstat::vgm(model = "Exp")
  )
  
  gau <- gstat::fit.variogram(
    empirical_variogram,
    gstat::vgm(model = "Gau")
  )
  
  list(
    Sph = sph,
    Exp = exp,
    Gau = gau
  )
}

# ============================================================
# 3. FIT MODELS
# ============================================================

san_models <- fit_variogram_models(v_san)
pig_models <- fit_variogram_models(v_pig)
pov_models <- fit_variogram_models(v_pov)

# ============================================================
# 4. INSPECT FITTED MODELS
# ============================================================

san_models$Sph
san_models$Exp
san_models$Gau

pig_models$Sph
pig_models$Exp
pig_models$Gau

pov_models$Sph
pov_models$Exp
pov_models$Gau

# ============================================================
# 5. EXTRACT SSE AND SINGULARITY
# ============================================================

get_model_diagnostics <- function(models, risk_factor) {
  
  data.frame(
    risk_factor = risk_factor,
    model = c(
      "Spherical",
      "Exponential",
      "Gaussian"
    ),
    
    SSErr = c(
      attr(models$Sph, "SSErr"),
      attr(models$Exp, "SSErr"),
      attr(models$Gau, "SSErr")
    ),
    
    singular = c(
      attr(models$Sph, "singular"),
      attr(models$Exp, "singular"),
      attr(models$Gau, "singular")
    )
  )
}

san_diagnostics <- get_model_diagnostics(
  san_models,
  "Sanitation"
)

pig_diagnostics <- get_model_diagnostics(
  pig_models,
  "Pig ownership"
)

pov_diagnostics <- get_model_diagnostics(
  pov_models,
  "Poverty"
)

variogram_diagnostics <- bind_rows(
  san_diagnostics,
  pig_diagnostics,
  pov_diagnostics
)

variogram_diagnostics

# ============================================================
# 6. EXTRACT MODEL PARAMETERS
# ============================================================

extract_parameters <- function(model, model_name, risk_factor) {
  
  structural_row <- model[
    model$model != "Nug",
  ]
  
  nugget_row <- model[
    model$model == "Nug",
  ]
  
  data.frame(
    risk_factor = risk_factor,
    model = model_name,
    
    nugget = ifelse(
      nrow(nugget_row) > 0,
      nugget_row$psill[1],
      NA
    ),
    
    partial_sill = structural_row$psill[1],
    
    range_parameter_m = structural_row$range[1],
    
    range_parameter_km =
      structural_row$range[1] / 1000
  )
}

variogram_parameters <- bind_rows(
  
  extract_parameters(
    san_models$Sph,
    "Spherical",
    "Sanitation"
  ),
  
  extract_parameters(
    san_models$Exp,
    "Exponential",
    "Sanitation"
  ),
  
  extract_parameters(
    san_models$Gau,
    "Gaussian",
    "Sanitation"
  ),
  
  extract_parameters(
    pig_models$Sph,
    "Spherical",
    "Pig ownership"
  ),
  
  extract_parameters(
    pig_models$Exp,
    "Exponential",
    "Pig ownership"
  ),
  
  extract_parameters(
    pig_models$Gau,
    "Gaussian",
    "Pig ownership"
  ),
  
  extract_parameters(
    pov_models$Sph,
    "Spherical",
    "Poverty"
  ),
  
  extract_parameters(
    pov_models$Exp,
    "Exponential",
    "Poverty"
  ),
  
  extract_parameters(
    pov_models$Gau,
    "Gaussian",
    "Poverty"
  )
)

variogram_parameters

# ============================================================
# 7. IDENTIFY LOWEST-SSE MODEL FOR EACH RISK FACTOR
# ============================================================

best_models <- variogram_diagnostics %>%
  group_by(risk_factor) %>%
  slice_min(
    order_by = SSErr,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

best_models

# ============================================================
# 8. FUNCTION TO CREATE MULTI-MODEL VARIOGRAM PLOT
# ============================================================

plot_variogram_models <- function(
    empirical,
    models,
    plot_title) {
  
  max_distance <- max(
    empirical$dist,
    na.rm = TRUE
  )
  
  sph_line <- gstat::variogramLine(
    models$Sph,
    maxdist = max_distance,
    n = 300
  ) %>%
    mutate(
      model_name = "Spherical"
    )
  
  exp_line <- gstat::variogramLine(
    models$Exp,
    maxdist = max_distance,
    n = 300
  ) %>%
    mutate(
      model_name = "Exponential"
    )
  
  gau_line <- gstat::variogramLine(
    models$Gau,
    maxdist = max_distance,
    n = 300
  ) %>%
    mutate(
      model_name = "Gaussian"
    )
  
  fitted_lines <- bind_rows(
    sph_line,
    exp_line,
    gau_line
  )
  
  ggplot() +
    
    geom_point(
      data = empirical,
      aes(
        x = dist / 1000,
        y = gamma
      ),
      size = 2
    ) +
    
    geom_line(
      data = fitted_lines,
      aes(
        x = dist / 1000,
        y = gamma,
        linetype = model_name
      ),
      linewidth = 0.8
    ) +
    
    labs(
      title = plot_title,
      x = "Distance (km)",
      y = "Semivariance",
      linetype = "Variogram model"
    ) +
    
    theme_classic(
      base_size = 11
    ) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 12
      ),
      
      legend.position = "right",
      
      legend.title = element_text(
        face = "bold"
      )
    )
}

# ============================================================
# 9. CREATE VARIOGRAM PLOTS
# ============================================================

variogram_san_plot <- plot_variogram_models(
  v_san,
  san_models,
  "Sanitation"
)

variogram_pig_plot <- plot_variogram_models(
  v_pig,
  pig_models,
  "Pig ownership"
)


variogram_pov_plot <- plot_variogram_models(
  v_pov,
  pov_models,
  "Poverty"
)

# View
variogram_san_plot
variogram_pig_plot 
variogram_pov_plot

# Effective ranges for exponential variograms
# approximately 3 × fitted exponential range parameter

san_effective_range <- 3 * 13594.11
pig_effective_range <- 3 * 33215.52
pov_effective_range <- 3 * 26988.65

# Check in km
san_effective_range / 1000
pig_effective_range / 1000
pov_effective_range / 1000

library(FNN)

coords <- st_coordinates(geodata_obj_sf)

# Find nearest neighbours
knn <- FNN::get.knn(
  coords,
  k = 1000
)

# Number of neighbours within each effective range
san_n <- rowSums(
  knn$nn.dist <= san_effective_range
)

pig_n <- rowSums(
  knn$nn.dist <= pig_effective_range
)

pov_n <- rowSums(
  knn$nn.dist <= pov_effective_range
)

# Examine distributions
summary(san_n)
summary(pig_n)
summary(pov_n)

# ============================================================
# SELECT KRIGING NEIGHBOURHOODS
# ============================================================

# Based on median number of observations within the
# effective range of each fitted exponential variogram

nmax_san <- 200
nmax_pig <- 900
nmax_pov <- 650

# ============================================================
# KRIGING
# ============================================================

# ------------------------------------------------------------
# A. Sanitation
# ------------------------------------------------------------

wc2_krige <- gstat::krige(
  formula = wc2 ~ 1,
  locations = geodata_obj_sf,
  newdata = grid_sf,
  model = san_models$Exp,
  nmax = nmax_san
)

# ------------------------------------------------------------
# B. Pig ownership
# ------------------------------------------------------------

pig_krige <- gstat::krige(
  formula = pig_prop ~ 1,
  locations = geodata_obj_sf,
  newdata = grid_sf,
  model = pig_models$Exp,
  nmax = nmax_pig
)

# ------------------------------------------------------------
# C. Poverty
# ------------------------------------------------------------

pov_krige <- gstat::krige(
  formula = w2 ~ 1,
  locations = geodata_obj_sf,
  newdata = grid_sf,
  model = pov_models$Exp,
  nmax = nmax_pov
)
