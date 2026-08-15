# ============================================================
# 03. UGANDA DISTRICT-LEVEL LISA (Local Getis-Ord Gi*)
# ============================================================
# Provenance: ADAPTED from the Murdoch University (MU) LISA
#   T. solium risk-mapping framework of Larkins et al. (2023),
#   Trop Med Infect Dis 8(4):221, doi:10.3390/tropicalmed8040221.
#   The original MU code (lisa_fns.R, lisa.R) is unpublished
#   and available on request from the authors; it is NOT
#   redistributed in this repository.
#
# Key adaptations from the original MU implementation:
#   * Input: 2016 Uganda DHS clusters aggregated to ADM2
#     districts (original: Lao PDR village-level data).
#   * Queen-contiguity weights and hotspot scoring (sum of
#     per-factor binary hotspot indicators, 0-5) follow the
#     MU cluster_analysis() logic.
#   * IMPORTANT adaptation: the MU original applied
#     local_joincount() to the binary village-level factors
#     (toilet, water) and local_gstar() to continuous ones.
#     Here ALL five factors are district-level continuous
#     proportions, so local_gstar() is applied to each.
#   * The MU pigs_only conditional scoring is retained as the
#     alternative score_pig variable.
#
# Prerequisite: R/01_uganda_prepare_data.R
#   (provides data_conflated and uganda_lakes_clip)
# ============================================================

if (!exists("data_conflated")) source("R/01_uganda_prepare_data.R")

# LISA METHOD ON UGANDA ADM2 
# ============================================================

library(sf)
library(dplyr)
library(rgeoda)
library(ggplot2)

sf::sf_use_s2(FALSE)

data_lisa <- data_conflated %>%
  st_make_valid() %>%
  mutate(
    uuid = row_number(),
    usid = ADM2_PCODE,
    pig = as.numeric(pig),
    sub = as.numeric(sub),
    pov = as.numeric(pov),
    toilet = as.numeric(toilet),
    water = as.numeric(water)
  )

queen_w <- queen_weights(data_lisa)

# ADAPTED from MU cluster_analysis() in lisa_fns.R (Larkins et al.
# 2023, doi:10.3390/tropicalmed8040221; unpublished, available on
# request from the authors). The MU original applied local_gstar()
# to continuous factors and local_joincount() to binary factors
# (toilet, water); here all five district-level factors are
# continuous proportions, so local_gstar() is applied to each.
# Hotspot scoring (sum of binary hotspot indicators, 0-5) and the
# pigs-conditional score follow the MU logic.
# Local Getis-Ord Gi* for all variables
pig_g    <- local_gstar(queen_w, data_lisa["pig"])
sub_g    <- local_gstar(queen_w, data_lisa["sub"])
pov_g    <- local_gstar(queen_w, data_lisa["pov"])
toilet_g <- local_gstar(queen_w, data_lisa["toilet"])
water_g  <- local_gstar(queen_w, data_lisa["water"])

clusters <- data_lisa %>%
  mutate(
    pig_hot    = if_else(pig_g$c_vals == 1, 1L, 0L),
    sub_hot    = if_else(sub_g$c_vals == 1, 1L, 0L),
    pov_hot    = if_else(pov_g$c_vals == 1, 1L, 0L),
    toilet_hot = if_else(toilet_g$c_vals == 1, 1L, 0L),
    water_hot  = if_else(water_g$c_vals == 1, 1L, 0L),
    
    score_any = pig_hot + sub_hot + pov_hot + toilet_hot + water_hot,
    
    score_pig = if_else(
      pig_hot == 1,
      score_any,
      0L
    ),
    
    score_pig_f = factor(score_pig, levels = 0:5),
    score_any_f = factor(score_any, levels = 0:5)
  )

# Check results
table(clusters$score_any)
table(clusters$score_pig)

colSums(
  st_drop_geometry(clusters)[, c(
    "pig_hot", "sub_hot", "pov_hot", "toilet_hot", "water_hot"
  )]
)
# Keep all score levels
clusters$score_any_f <- factor(
  clusters$score_any,
  levels = 0:5
)

# Create one dummy polygon with score 5
dummy_5 <- clusters[1, ] %>%
  mutate(
    score_any_f = factor("5", levels = as.character(0:5))
  )

lisa_map_any <- ggplot() +
  
  # Actual districts
  geom_sf(
    data = clusters,
    aes(fill = score_any_f),
    color = "grey90",
    linewidth = 0.12
  ) +
  
  # Water bodies
  geom_sf(
    data = uganda_lakes_clip,
    fill = "#d9edf7",
    color = "#b8d8e8",
    linewidth = 0.1
  ) +
  
  # Invisible dummy polygon purely to create the score-5 legend key
  geom_sf(
    data = dummy_5,
    aes(fill = score_any_f),
    alpha = 0,
    color = NA,
    show.legend = TRUE
  ) +
  
  scale_fill_manual(
    values = c(
      "0" = "#ffffcc",
      "1" = "#feb24c",
      "2" = "#f03b20",
      "3" = "#bd0026",
      "4" = "#4d0000",
      "5" = "#000000"
    ),
    limits = as.character(0:5),
    breaks = as.character(0:5),
    drop = FALSE,
    name = "Risk category"
  ) +
  
  guides(
    fill = guide_legend(
      override.aes = list(
        alpha = 1
      )
    )
  ) +
  
  coord_sf(expand = FALSE) +
  
  theme_void(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold", size = 15, hjust = 0),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.45, "cm"),
    plot.margin = margin(10, 10, 10, 10)
  )

lisa_map_any



 
table(clusters$score_any)
table(clusters$score_pig)

colSums(
  st_drop_geometry(clusters)[, c(
    "pig_hot", "sub_hot", "pov_hot", "toilet_hot", "water_hot"
  )]
)

# ------------------------------------------------------------
# 8. Save LISA district-level results
# ------------------------------------------------------------

uganda_district_lisa_risk <- clusters %>%
  st_drop_geometry() %>%
  dplyr::select(
    ADM2_EN,
    ADM2_PCODE,
    ADM1_EN,
    n_clusters,
    total_households,
    pig,
    toilet,
    sub,
    pov,
    water,
    pig_hot,
    toilet_hot,
    sub_hot,
    pov_hot,
    water_hot,
    score_any,
    score_pig
  ) %>%
  mutate(
    cat_any = case_when(
      score_any == 0 ~ "Very low",
      score_any == 1 ~ "Low",
      score_any == 2 ~ "Medium",
      score_any == 3 ~ "High",
      score_any >= 4 ~ "Very high"
    ),
    cat_pig = case_when(
      score_pig == 0 ~ "Very low",
      score_pig == 1 ~ "Low",
      score_pig == 2 ~ "Medium",
      score_pig == 3 ~ "High",
      score_pig >= 4 ~ "Very high"
    )
  )

write_csv(
  uganda_district_lisa_risk,
  "outputs/uganda_district_lisa_risk.csv"
)

st_write(
  clusters,
  "outputs/uganda_district_lisa_risk.gpkg",
  delete_dsn = TRUE
)
