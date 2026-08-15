# ============================================================
# 07. LAO PDR: ICL-ILRI CLASSIFICATION AND EXPLORATORY PCA
# ============================================================
# Provenance: sections 1-9 ADAPTED from the ICL-ILRI framework
#   of Ngwili et al. (2023), doi:10.1016/j.ijid.2023.02.001
#   (66th-percentile binary risk surfaces and overlap
#   classification A/B/C..ABC, applied here to Lao PDR).
#   Sections 10-18 (PCA-derived weighting, equal-weight vs
#   PCA-weighted continuous composite scores, and their
#   comparison) are ORIGINAL to this project.
#
# Prerequisite: R/06_lao_kriging.R (provides admin_lao,
#   lao_points, wc2_krige, pig_krige, pov_krige)
# ============================================================

if (!exists("wc2_krige")) source("R/06_lao_kriging.R")

library(dplyr)
library(tidyr)
library(terra)
library(ggplot2)

# ============================================================
# 1. CONVERT KRIGING OUTPUTS TO RASTERS
# ============================================================

# ------------------------------------------------------------
# Create common 1-km raster template
# ------------------------------------------------------------

raster_template <- terra::rast(
  terra::ext(
    terra::vect(admin_lao)
  ),
  resolution = 1000,
  crs = terra::crs(
    terra::vect(admin_lao)
  )
)

# ------------------------------------------------------------
# A. Sanitation
# ------------------------------------------------------------

san_raster <- terra::rasterize(
  terra::vect(wc2_krige),
  raster_template,
  field = "var1.pred"
)

san_raster <- terra::mask(
  san_raster,
  terra::vect(admin_lao)
)

# ------------------------------------------------------------
# B. Pig ownership
# ------------------------------------------------------------

pig_raster <- terra::rasterize(
  terra::vect(pig_krige),
  raster_template,
  field = "var1.pred"
)

pig_raster <- terra::mask(
  pig_raster,
  terra::vect(admin_lao)
)

# ------------------------------------------------------------
# C. Poverty
# ------------------------------------------------------------

pov_raster <- terra::rasterize(
  terra::vect(pov_krige),
  raster_template,
  field = "var1.pred"
)

pov_raster <- terra::mask(
  pov_raster,
  terra::vect(admin_lao)
)

# Check ranges
terra::global(san_raster, "range", na.rm = TRUE)
terra::global(pig_raster, "range", na.rm = TRUE)
terra::global(pov_raster, "range", na.rm = TRUE)


# ============================================================
# 2. APPLY ORIGINAL 66th-PERCENTILE THRESHOLDS
# ============================================================

san_threshold <- quantile(
  terra::values(san_raster),
  probs = 0.66,
  na.rm = TRUE
)

pig_threshold <- quantile(
  terra::values(pig_raster),
  probs = 0.66,
  na.rm = TRUE
)

pov_threshold <- quantile(
  terra::values(pov_raster),
  probs = 0.66,
  na.rm = TRUE
)

cat(
  "\n66th percentile thresholds:\n",
  "Sanitation =", san_threshold, "\n",
  "Pig        =", pig_threshold, "\n",
  "Poverty    =", pov_threshold, "\n"
)


# ============================================================
# 3. CREATE BINARY HIGH-RISK SURFACES
# ============================================================

san_b <- terra::ifel(
  san_raster > san_threshold,
  1,
  0
)

pig_b <- terra::ifel(
  pig_raster > pig_threshold,
  1,
  0
)

pov_b <- terra::ifel(
  pov_raster > pov_threshold,
  1,
  0
)

# Check
terra::freq(san_b)
terra::freq(pig_b)
terra::freq(pov_b)


# ============================================================
# 4. ORIGINAL ICL–ILRI OVERLAP CLASSIFICATION
# ============================================================

# Encode combinations as:
#
# 0 = All low
# 1 = A: sanitation
# 2 = B: pig ownership
# 3 = C: poverty
# 4 = AB
# 5 = AC
# 6 = BC
# 7 = ABC

icl_class <- san_b
icl_class[] <- NA

# All low
icl_class[
  san_b == 0 &
    pig_b == 0 &
    pov_b == 0
] <- 0

# A: sanitation
icl_class[
  san_b == 1 &
    pig_b == 0 &
    pov_b == 0
] <- 1

# B: pig
icl_class[
  san_b == 0 &
    pig_b == 1 &
    pov_b == 0
] <- 2

# C: poverty
icl_class[
  san_b == 0 &
    pig_b == 0 &
    pov_b == 1
] <- 3

# AB: sanitation + pig
icl_class[
  san_b == 1 &
    pig_b == 1 &
    pov_b == 0
] <- 4

# AC: sanitation + poverty
icl_class[
  san_b == 1 &
    pig_b == 0 &
    pov_b == 1
] <- 5

# BC: pig + poverty
icl_class[
  san_b == 0 &
    pig_b == 1 &
    pov_b == 1
] <- 6

# ABC
icl_class[
  san_b == 1 &
    pig_b == 1 &
    pov_b == 1
] <- 7


# ============================================================
# 5. RISK CATEGORY LABELS
# ============================================================

risk_labels <- c(
  "All low",
  "A: sanitation",
  "B: pig ownership",
  "C: poverty",
  "AB: sanitation + pig",
  "AC: sanitation + poverty",
  "BC: pig + poverty",
  "ABC: all three"
)


# ============================================================
# 6. EXTRACT ORIGINAL ICL–ILRI CLASS TO VILLAGES
# ============================================================

# Modal raster category within each village polygon

village_icl_class <- terra::extract(
  icl_class,
  terra::vect(admin_lao),
  fun = modal,
  na.rm = TRUE
)

lao_village_results <- admin_lao

lao_village_results$icl_risk_value <-
  village_icl_class[[2]]

lao_village_results <- lao_village_results %>%
  mutate(
    icl_risk_category = factor(
      icl_risk_value,
      levels = 0:7,
      labels = risk_labels
    )
  )


# ============================================================
# 7. VILLAGE-LEVEL ICL–ILRI SUMMARY
# ============================================================

icl_village_summary <- lao_village_results %>%
  st_drop_geometry() %>%
  count(
    icl_risk_value,
    name = "village_count"
  ) %>%
  tidyr::complete(
    icl_risk_value = 0:7,
    fill = list(village_count = 0)
  ) %>%
  mutate(
    risk_category =
      risk_labels[icl_risk_value + 1],
    
    percent =
      village_count /
      sum(village_count) * 100
  ) %>%
  dplyr::select(
    icl_risk_value,
    risk_category,
    village_count,
    percent
  )

icl_village_summary

# Check total
sum(icl_village_summary$village_count)
sum(icl_village_summary$percent)


# ============================================================
# 8. ORIGINAL ICL–ILRI HIGH-RISK SUMMARY
# ============================================================

# Original high-risk definition:
# >= 2 elevated risk factors = AB, AC, BC, ABC

icl_high_summary <- lao_village_results %>%
  st_drop_geometry() %>%
  summarise(
    total_villages = n(),
    
    high_risk_villages =
      sum(
        icl_risk_value %in% c(4, 5, 6, 7),
        na.rm = TRUE
      ),
    
    high_risk_percent =
      high_risk_villages /
      total_villages * 100
  )

icl_high_summary


# ============================================================
# 9. ORIGINAL ICL–ILRI VILLAGE MAP
# ============================================================

icl_village_map <- ggplot(
  lao_village_results
) +
  
  geom_sf(
    aes(fill = icl_risk_category),
    color = NA
  ) +
  
  scale_fill_manual(
    values = c(
      "All low" = "gray90",
      "A: sanitation" = "gold",
      "B: pig ownership" = "darkorchid1",
      "C: poverty" = "red1",
      "AB: sanitation + pig" = "springgreen",
      "AC: sanitation + poverty" = "orange",
      "BC: pig + poverty" = "plum1",
      "ABC: all three" = "brown"
    ),
    drop = FALSE,
    name = "Risk category"
  ) +
  
  coord_sf(
    datum = NA,
    expand = FALSE
  ) +
  
  theme_void(base_size = 12) +
  
  theme(
    legend.position = "right",
    
    legend.title = element_text(
      face = "bold",
      size = 10
    ),
    
    legend.text = element_text(
      size = 8
    ),
    
    legend.key.size = unit(
      0.4,
      "cm"
    ),
    
    plot.margin = margin(
      10, 10, 10, 10
    )
  )

icl_village_map


# ============================================================
# 10. PCA-DERIVED WEIGHTS
# ============================================================

pca_data <- lao_points %>%
  st_drop_geometry() %>%
  dplyr::select(
    sanitation = wc2,
    poverty = w2,
    pig = pig_prop
  )

pca <- prcomp(
  pca_data,
  center = TRUE,
  scale. = TRUE
)

# Variance explained
summary(pca)

# Loadings
pca$rotation

# PC1 weights
pc1_loadings <- pca$rotation[, 1]

pca_weights <- pc1_loadings^2
pca_weights <- pca_weights /
  sum(pca_weights)

pca_weights

w_san <- as.numeric(
  pca_weights["sanitation"]
)

w_pov <- as.numeric(
  pca_weights["poverty"]
)

w_pig <- as.numeric(
  pca_weights["pig"]
)

cat(
  "\nPCA weights:\n",
  "Sanitation =", round(w_san, 3), "\n",
  "Poverty    =", round(w_pov, 3), "\n",
  "Pig        =", round(w_pig, 3), "\n"
)


# ============================================================
# 11. CREATE TWO CONTINUOUS COMPOSITE SCORES
# ============================================================

# ------------------------------------------------------------
# A. Equal-weight score
# ------------------------------------------------------------

equal_score_raster <- (
  san_b +
    pig_b +
    pov_b
) / 3


# ------------------------------------------------------------
# B. PCA-weighted score
# ------------------------------------------------------------

pca_score_raster <-
  (san_b * w_san) +
  (pig_b * w_pig) +
  (pov_b * w_pov)


# ============================================================
# 12. EXTRACT CONTINUOUS SCORES TO VILLAGES
# ============================================================

# Mean continuous score across raster cells in each village

village_equal_score <- terra::extract(
  equal_score_raster,
  terra::vect(admin_lao),
  fun = mean,
  na.rm = TRUE
)

village_pca_score <- terra::extract(
  pca_score_raster,
  terra::vect(admin_lao),
  fun = mean,
  na.rm = TRUE
)

lao_village_results$equal_score <-
  village_equal_score[[2]]

lao_village_results$pca_score <-
  village_pca_score[[2]]


# ============================================================
# 13. DIFFERENCE BETWEEN WEIGHTING APPROACHES
# ============================================================

lao_village_results <- lao_village_results %>%
  mutate(
    score_difference =
      pca_score - equal_score,
    
    absolute_difference =
      abs(score_difference)
  )

summary(
  lao_village_results$equal_score
)

summary(
  lao_village_results$pca_score
)

summary(
  lao_village_results$absolute_difference
)


# ============================================================
# 14. SPEARMAN CORRELATION
# ============================================================

pca_equal_spearman <- cor(
  lao_village_results$equal_score,
  lao_village_results$pca_score,
  method = "spearman",
  use = "complete.obs"
)

pca_equal_spearman


# Mean absolute difference
mean_absolute_difference <- mean(
  lao_village_results$absolute_difference,
  na.rm = TRUE
)

# Maximum absolute difference
max_absolute_difference <- max(
  lao_village_results$absolute_difference,
  na.rm = TRUE
)

cat(
  "\nEqual vs PCA comparison:\n",
  "Spearman rho =",
  round(pca_equal_spearman, 3),
  "\n",
  "Mean absolute difference =",
  round(mean_absolute_difference, 3),
  "\n",
  "Maximum absolute difference =",
  round(max_absolute_difference, 3),
  "\n"
)


# ============================================================
# 15. EQUAL-WEIGHT CONTINUOUS VILLAGE MAP
# ============================================================

equal_score_map <- ggplot(
  lao_village_results
) +
  
  geom_sf(
    aes(fill = equal_score),
    color = NA
  ) +
  
  scale_fill_viridis_c(
    limits = c(0, 1),
    name = "Risk score"
  ) +
  
  coord_sf(
    datum = NA,
    expand = FALSE
  ) +
  
  theme_void(base_size = 12) +
  
  theme(
    legend.position = "right",
    
    legend.title = element_text(
      face = "bold",
      size = 10
    ),
    
    legend.text = element_text(
      size = 8
    ),
    
    legend.key.height = unit(
      1.3,
      "cm"
    )
  )

equal_score_map


# ============================================================
# 16. PCA-WEIGHTED CONTINUOUS VILLAGE MAP
# ============================================================

pca_score_map <- ggplot(
  lao_village_results
) +
  
  geom_sf(
    aes(fill = pca_score),
    color = NA
  ) +
  
  # SAME 0-1 SCALE FOR DIRECT COMPARISON
  scale_fill_viridis_c(
    limits = c(0, 1),
    name = "Risk score"
  ) +
  
  coord_sf(
    datum = NA,
    expand = FALSE
  ) +
  
  theme_void(base_size = 12) +
  
  theme(
    legend.position = "right",
    
    legend.title = element_text(
      face = "bold",
      size = 10
    ),
    
    legend.text = element_text(
      size = 8
    ),
    
    legend.key.height = unit(
      1.3,
      "cm"
    )
  )

pca_score_map


# ============================================================
# 17. OPTIONAL DIFFERENCE MAP
# ============================================================

difference_limit <- max(
  abs(
    lao_village_results$score_difference
  ),
  na.rm = TRUE
)

difference_map <- ggplot(
  lao_village_results
) +
  
  geom_sf(
    aes(fill = score_difference),
    color = NA
  ) +
  
  scale_fill_gradient2(
    midpoint = 0,
    
    limits = c(
      -difference_limit,
      difference_limit
    ),
    
    name = "PCA - equal\nrisk score"
  ) +
  
  coord_sf(
    datum = NA,
    expand = FALSE
  ) +
  
  theme_void(base_size = 12) +
  
  theme(
    legend.position = "right",
    
    legend.title = element_text(
      face = "bold",
      size = 10
    )
  )

difference_map


# ============================================================
# 18. OPTIONAL SCORE SCATTERPLOT
# ============================================================

score_scatter <- ggplot(
  st_drop_geometry(
    lao_village_results
  ),
  aes(
    x = equal_score,
    y = pca_score
  )
) +
  
  geom_point(
    alpha = 0.25,
    size = 0.7
  ) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  
  coord_equal(
    xlim = c(0, 1),
    ylim = c(0, 1)
  ) +
  
  labs(
    x = "Equal-weight risk score",
    y = "PCA-weighted risk score"
  ) +
  
  theme_classic(base_size = 11)

score_scatter


# ============================================================
# 19. SAVE OUTPUTS
# ============================================================

# ------------------------------------------------------------
# Original ICL–ILRI categorical raster
# ------------------------------------------------------------

terra::writeRaster(
  icl_class,
  "outputs/lao_ICLILRI_overlap_class.tif",
  overwrite = TRUE
)

# ------------------------------------------------------------
# Continuous score rasters
# ------------------------------------------------------------

terra::writeRaster(
  equal_score_raster,
  "outputs/lao_equal_weight_continuous_score.tif",
  overwrite = TRUE
)

terra::writeRaster(
  pca_score_raster,
  "outputs/lao_PCA_weighted_continuous_score.tif",
  overwrite = TRUE
)

# ------------------------------------------------------------
# Village-level spatial dataset
# ------------------------------------------------------------

st_write(
  lao_village_results,
  "outputs/lao_ICLILRI_PCA_village_results.gpkg",
  delete_dsn = TRUE
)

# ------------------------------------------------------------
# Village-level CSV
# ------------------------------------------------------------

write.csv(
  st_drop_geometry(
    lao_village_results
  ),
  "outputs/lao_ICLILRI_PCA_village_results.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# ICL–ILRI category summary
# ------------------------------------------------------------

write.csv(
  icl_village_summary,
  "outputs/lao_ICLILRI_village_summary.csv",
  row.names = FALSE
)


# ============================================================
# 20. SAVE FIGURES
# ============================================================

ggsave(
  "outputs/lao_ICLILRI_village_map.png",
  icl_village_map,
  width = 7,
  height = 8,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_equal_weight_continuous_village_map.png",
  equal_score_map,
  width = 7,
  height = 8,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_PCA_weighted_continuous_village_map.png",
  pca_score_map,
  width = 7,
  height = 8,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_PCA_equal_difference_map.png",
  difference_map,
  width = 7,
  height = 8,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_PCA_equal_score_scatter.png",
  score_scatter,
  width = 6,
  height = 6,
  dpi = 600,
  bg = "white"
)
