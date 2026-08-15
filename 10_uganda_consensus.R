# ============================================================
# 10. UGANDA CONSENSUS AND UNCERTAINTY MAPS
# ============================================================
# Provenance: ORIGINAL to this project. Combines the binary
#   high-risk classifications from the MCDA, LISA and ICL-ILRI
#   frameworks into consensus (0-3 frameworks) and uncertainty
#   maps, using both the original framework-specific
#   classifications and the standardised upper-25% threshold.
#
# Prerequisite: R/08_uganda_comparison.R (provides uganda_compare)
#
# FIX vs thesis draft code: the top-25% join previously passed
#   dplyr::select() as a stray argument to left_join(); the
#   select is now inside the pipe (as in the original-
#   classification join above it). No numeric results change.
# ============================================================

if (!exists("uganda_compare")) source("R/08_uganda_comparison.R")

library(sf)
library(dplyr)
library(ggplot2)
library(readr)


# ------------------------------------------------------------
# 1. Prepare new Uganda ADM2 shapefile
# ------------------------------------------------------------

uganda_shp_new = st_read("data/uga_admbnda_adm2_ubos_20200824.shp") %>%
  st_make_valid()

districts <- uganda_shp_new %>%
  rename(
    adm2_pcode = ADM2_PCODE,
    adm2_name = ADM2_EN,
    adm1_name = ADM1_EN
  )

# Check
nrow(districts)
length(unique(districts$adm2_pcode))

# ------------------------------------------------------------
# 2. Create consensus and uncertainty variables
# ------------------------------------------------------------

uganda_consensus <- uganda_compare %>%
  mutate(
    consensus_score =
      as.integer(mcda_high_original) +
      as.integer(lisa_high_original) +
      as.integer(icl_high_original),
    
    consensus_cat = case_when(
      consensus_score == 0 ~ "0 methods: low priority",
      consensus_score == 1 ~ "1 method: possible/emerging risk",
      consensus_score == 2 ~ "2 methods: high priority",
      consensus_score == 3 ~ "3 methods: very high priority"
    ),
    
    uncertainty_cat = case_when(
      consensus_score %in% c(0, 3) ~ "Low uncertainty",
      consensus_score == 2 ~ "Moderate uncertainty",
      consensus_score == 1 ~ "High uncertainty"
    )
  )

# ------------------------------------------------------------
# 3. Join comparison results to district geometry
# ------------------------------------------------------------

uganda_consensus_map <- districts %>%
  left_join(
    uganda_consensus %>%
      dplyr::select(
        -adm2_name,
        -adm1_name
      ),
    by = "adm2_pcode"
  )

# ------------------------------------------------------------
# 4. Consensus map
# ------------------------------------------------------------

consensus_map <- ggplot(uganda_consensus_map) +
  geom_sf(
    aes(fill = factor(consensus_score)),
    color = "grey85",
    linewidth = 0.08
  ) +
  scale_fill_manual(
    values = c(
      "0" = "#f2f2f2",
      "1" = "#fdd49e",
      "2" = "#fc8d59",
      "3" = "#b30000"
    ),
    labels = c(
      "0" = "0 methods",
      "1" = "1 method",
      "2" = "2 methods",
      "3" = "3 methods"
    ),
    drop = FALSE,
    name = "Consensus"
  ) +
  coord_sf(datum = NA) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 10, colour = "grey30", hjust = 0),
    plot.caption = element_text(size = 8, colour = "grey40", hjust = 0),
    legend.position = "bottom",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    legend.key.width = unit(1.1, "cm"),
    plot.margin = margin(8, 8, 8, 8)
  ) +
  labs(
    title = "Consensus risk classification",
    subtitle = "Number of frameworks classifying each ADM2 district as high risk",
    caption = "Frameworks: MCDA, LISA and ICL–ILRI"
  )

consensus_map

ggsave(
  "outputs/uganda_consensus_map_professional.png",
  consensus_map,
  width = 6.5,
  height = 7,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/uganda_consensus_map_professional.pdf",
  consensus_map,
  width = 6.5,
  height = 7,
  bg = "white"
)

ggsave(
  "outputs/uganda_consensus_map.png",
  consensus_map,
  width = 7,
  height = 7,
  dpi = 300
)

# ------------------------------------------------------------
# 5. Uncertainty map
# ------------------------------------------------------------

uncertainty_map <- ggplot(uganda_consensus_map) +
  geom_sf(
    aes(fill = uncertainty_cat),
    color = "grey85",
    linewidth = 0.08
  ) +
  scale_fill_manual(
    values = c(
      "Low uncertainty" = "#d9f0d3",
      "Moderate uncertainty" = "#fee8c8",
      "High uncertainty" = "#e34a33"
    ),
    drop = FALSE,
    name = "Uncertainty"
  ) +
  coord_sf(datum = NA) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 10, colour = "grey30", hjust = 0),
    plot.caption = element_text(size = 8, colour = "grey40", hjust = 0),
    legend.position = "bottom",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    legend.key.width = unit(1.1, "cm"),
    plot.margin = margin(8, 8, 8, 8)
  ) +
  labs(
    title = "Mapping uncertainty",
    subtitle = "Agreement uncertainty across MCDA, LISA and ICL–ILRI classifications",
    caption = "Low uncertainty = 0 or 3 methods agree; high uncertainty = only 1 method identifies high risk"
  )

uncertainty_map

ggsave(
  "outputs/uganda_uncertainty_map.png",
  uncertainty_map,
  width = 7,
  height = 7,
  dpi = 300
)

# ------------------------------------------------------------
# 6. Save spatial and non-spatial outputs
# ------------------------------------------------------------

write_csv(
  st_drop_geometry(uganda_consensus_map),
  "outputs/uganda_consensus_uncertainty_results.csv"
)

st_write(
  uganda_consensus_map,
  "outputs/uganda_consensus_uncertainty_map.gpkg",
  delete_dsn = TRUE
)

# ============================================================
# TOP 25% CONSENSUS MAP
# Uganda ADM2
# ============================================================

# ------------------------------------------------------------
# 1. Create top 25% consensus variables
# ------------------------------------------------------------

uganda_top25_consensus <- uganda_compare %>%
  mutate(
    consensus_top25_score =
      as.integer(mcda_high_top25) +
      as.integer(lisa_high_top25) +
      as.integer(icl_high_top25),
    
    consensus_top25_cat = case_when(
      consensus_top25_score == 0 ~ "0 methods: not top 25%",
      consensus_top25_score == 1 ~ "1 method: limited agreement",
      consensus_top25_score == 2 ~ "2 methods: strong agreement",
      consensus_top25_score == 3 ~ "3 methods: full agreement"
    ),
    
    uncertainty_top25_cat = case_when(
      consensus_top25_score %in% c(0, 3) ~ "Low uncertainty",
      consensus_top25_score == 2 ~ "Moderate uncertainty",
      consensus_top25_score == 1 ~ "High uncertainty"
    )
  )

# ------------------------------------------------------------
# 2. Join to Uganda district polygons
# ------------------------------------------------------------

uganda_top25_consensus_map <- districts %>%
  left_join(
    uganda_top25_consensus %>%
      dplyr::select(
        -adm2_name,
        -adm1_name
      ),
    by = "adm2_pcode"
  )


# ------------------------------------------------------------
# 3. Plot top 25% consensus map
# ------------------------------------------------------------

top25_consensus_map <- ggplot(uganda_top25_consensus_map) +
  geom_sf(
    aes(fill = factor(consensus_top25_score)),
    color = "grey85",
    linewidth = 0.08
  ) +
  scale_fill_manual(
    values = c(
      "0" = "#f2f2f2",
      "1" = "#fdd49e",
      "2" = "#fc8d59",
      "3" = "#b30000"
    ),
    labels = c(
      "0" = "0 methods",
      "1" = "1 method",
      "2" = "2 methods",
      "3" = "3 methods"
    ),
    drop = FALSE,
    name = "Consensus"
  ) +
  coord_sf(datum = NA) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 10, colour = "grey30", hjust = 0),
    plot.caption = element_text(size = 8, colour = "grey40", hjust = 0),
    legend.position = "bottom",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    legend.key.width = unit(1.1, "cm"),
    plot.margin = margin(8, 8, 8, 8)
  ) +
  labs(
    title = "Top 25% consensus risk classification",
    subtitle = "Number of frameworks ranking each ADM2 district in their highest-risk quartile",
    caption = "Frameworks: MCDA, LISA and ICL–ILRI"
  )

top25_consensus_map

ggsave(
  "outputs/uganda_top25_consensus_map_professional.png",
  top25_consensus_map,
  width = 6.5,
  height = 7,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/uganda_top25_consensus_map_professional.pdf",
  top25_consensus_map,
  width = 6.5,
  height = 7,
  bg = "white"
)

# ------------------------------------------------------------
# 4. Optional top 25% uncertainty map
# ------------------------------------------------------------

top25_uncertainty_map <- ggplot(uganda_top25_consensus_map) +
  geom_sf(
    aes(fill = uncertainty_top25_cat),
    color = "grey85",
    linewidth = 0.08
  ) +
  scale_fill_manual(
    values = c(
      "Low uncertainty" = "#d9f0d3",
      "Moderate uncertainty" = "#fee8c8",
      "High uncertainty" = "#e34a33"
    ),
    drop = FALSE,
    name = "Uncertainty"
  ) +
  coord_sf(datum = NA) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 10, colour = "grey30", hjust = 0),
    plot.caption = element_text(size = 8, colour = "grey40", hjust = 0),
    legend.position = "bottom",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    legend.key.width = unit(1.1, "cm"),
    plot.margin = margin(8, 8, 8, 8)
  ) +
  labs(
    title = "Top 25% mapping uncertainty",
    subtitle = "Uncertainty based on agreement in highest-risk quartile classification",
    caption = "Low uncertainty = 0 or 3 methods agree; high uncertainty = only 1 method identifies top-quartile risk"
  )

top25_uncertainty_map

ggsave(
  "outputs/uganda_top25_uncertainty_map_professional.png",
  top25_uncertainty_map,
  width = 6.5,
  height = 7,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/uganda_top25_uncertainty_map_professional.pdf",
  top25_uncertainty_map,
  width = 6.5,
  height = 7,
  bg = "white"
)

# ------------------------------------------------------------
# 5. Save top 25% consensus outputs
# ------------------------------------------------------------

write_csv(
  st_drop_geometry(uganda_top25_consensus_map),
  "outputs/uganda_top25_consensus_uncertainty_results.csv"
)

st_write(
  uganda_top25_consensus_map,
  "outputs/uganda_top25_consensus_uncertainty_map.gpkg",
  delete_dsn = TRUE
)

uganda_all_consensus_results <- uganda_compare %>%
  mutate(
    # Original consensus
    consensus_score =
      as.integer(mcda_high_original) +
      as.integer(lisa_high_original) +
      as.integer(icl_high_original),
    
    consensus_cat = case_when(
      consensus_score == 0 ~ "0 methods",
      consensus_score == 1 ~ "1 method",
      consensus_score == 2 ~ "2 methods",
      consensus_score == 3 ~ "3 methods"
    ),
    
    # Top 25% consensus
    consensus_top25_score =
      as.integer(mcda_high_top25) +
      as.integer(lisa_high_top25) +
      as.integer(icl_high_top25),
    
    consensus_top25_cat = case_when(
      consensus_top25_score == 0 ~ "0 methods",
      consensus_top25_score == 1 ~ "1 method",
      consensus_top25_score == 2 ~ "2 methods",
      consensus_top25_score == 3 ~ "3 methods"
    )
  ) %>%
  dplyr::select(
    adm2_pcode,
    adm2_name,
    adm1_name,
    
    mcda_score,
    lisa_score,
    icl_score,
    
    mcda_high_original,
    lisa_high_original,
    icl_high_original,
    consensus_score,
    consensus_cat,
    
    mcda_high_top25,
    lisa_high_top25,
    icl_high_top25,
    consensus_top25_score,
    consensus_top25_cat
  )

write_csv(
  uganda_all_consensus_results,
  "outputs/uganda_all_consensus_results.csv"
)

uganda_all_consensus_results %>%
  count(consensus_top25_score) %>%
  mutate(
    percent = n / sum(n) * 100
  )
