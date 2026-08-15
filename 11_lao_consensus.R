# ============================================================
# 11. LAO PDR CONSENSUS AND UNCERTAINTY MAPS
# ============================================================
# Provenance: ORIGINAL to this project. Village-level consensus
#   (0-3 frameworks) and uncertainty maps for Lao PDR, using
#   original framework-specific classifications and the
#   standardised upper-25% threshold.
#
# Prerequisite: R/09_lao_comparison.R (provides lao_compare)
# ============================================================

if (!exists("lao_compare")) source("R/09_lao_comparison.R")

library(sf)
library(dplyr)
library(ggplot2)
library(readr)


# ------------------------------------------------------------
# 1. Read Lao village polygons
# ------------------------------------------------------------

lao_final <- readRDS("data/lao_final.rds") %>%
  st_make_valid()

# ------------------------------------------------------------
# 2. Create consensus and uncertainty variables
# ------------------------------------------------------------

lao_consensus <- lao_compare %>%
  mutate(
    consensus_score =
      as.integer(mcda_high_original) +
      as.integer(lisa_high_original) +
      as.integer(pcc_high_original),
    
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
# 3. Join to Lao village polygons
# ------------------------------------------------------------

lao_consensus_map <- lao_final %>%
  left_join(
    lao_consensus %>%
      dplyr::select(
        uuid,
        mcda_high_original,
        lisa_high_original,
        pcc_high_original,
        consensus_score,
        consensus_cat,
        uncertainty_cat
      ),
    by = "uuid"
  )

# ------------------------------------------------------------
# 4. Professional consensus map
# ------------------------------------------------------------

lao_consensus_plot <- ggplot(lao_consensus_map) +
  geom_sf(
    aes(fill = factor(consensus_score)),
    color = NA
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
    subtitle = "Number of frameworks classifying each village as high risk",
    caption = "Frameworks: MCDA, LISA and ICL–ILRI"
  )

lao_consensus_plot

ggsave(
  "outputs/lao_consensus_map_professional.png",
  lao_consensus_plot,
  width = 6.5,
  height = 7,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_consensus_map_professional.pdf",
  lao_consensus_plot,
  width = 6.5,
  height = 7,
  bg = "white"
)

# ------------------------------------------------------------
# 5. Professional uncertainty map
# ------------------------------------------------------------

lao_uncertainty_plot <- ggplot(lao_consensus_map) +
  geom_sf(
    aes(fill = uncertainty_cat),
    color = NA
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

lao_uncertainty_plot

ggsave(
  "outputs/lao_uncertainty_map_professional.png",
  lao_uncertainty_plot,
  width = 6.5,
  height = 7,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_uncertainty_map_professional.pdf",
  lao_uncertainty_plot,
  width = 6.5,
  height = 7,
  bg = "white"
)

# ------------------------------------------------------------
# 6. Save consensus/uncertainty results
# ------------------------------------------------------------

write_csv(
  st_drop_geometry(lao_consensus_map),
  "outputs/lao_consensus_uncertainty_results.csv"
)

st_write(
  lao_consensus_map,
  "outputs/lao_consensus_uncertainty_map.gpkg",
  delete_dsn = TRUE
)

# ============================================================
# TOP 25% CONSENSUS MAP
# Lao village level
# ============================================================

# ------------------------------------------------------------
# 1. Create top 25% consensus variables
# ------------------------------------------------------------

lao_top25_consensus <- lao_compare %>%
  mutate(
    consensus_top25_score =
      as.integer(mcda_high_top25) +
      as.integer(lisa_high_top25) +
      as.integer(pcc_high_top25),
    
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
# 2. Join to Lao village polygons
# ------------------------------------------------------------

lao_final <- lao_final %>%
  mutate(uuid = as.character(uuid))

lao_top25_consensus <- lao_top25_consensus %>%
  mutate(uuid = as.character(uuid))

lao_top25_consensus_map <- lao_final %>%
  left_join(
    lao_top25_consensus %>%
      dplyr::select(
        uuid,
        mcda_high_top25,
        lisa_high_top25,
        pcc_high_top25,
        consensus_top25_score,
        consensus_top25_cat,
        uncertainty_top25_cat
      ),
    by = "uuid"
  )

# Check join
table(lao_top25_consensus_map$consensus_top25_score, useNA = "ifany")

# ------------------------------------------------------------
# 3. Plot top 25% consensus map
# ------------------------------------------------------------

lao_top25_consensus_plot <- ggplot(lao_top25_consensus_map) +
  geom_sf(
    aes(fill = factor(consensus_top25_score)),
    color = NA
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
    subtitle = "Number of frameworks ranking each village in their highest-risk quartile",
    caption = "Frameworks: MCDA, LISA and ICL–ILRI"
  )

lao_top25_consensus_plot

ggsave(
  "outputs/lao_top25_consensus_map_professional.png",
  lao_top25_consensus_plot,
  width = 6.5,
  height = 7,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_top25_consensus_map_professional.pdf",
  lao_top25_consensus_plot,
  width = 6.5,
  height = 7,
  bg = "white"
)

# ------------------------------------------------------------
# 4. Plot top 25% uncertainty map
# ------------------------------------------------------------

lao_top25_uncertainty_plot <- ggplot(lao_top25_consensus_map) +
  geom_sf(
    aes(fill = uncertainty_top25_cat),
    color = NA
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

lao_top25_uncertainty_plot

ggsave(
  "outputs/lao_top25_uncertainty_map_professional.png",
  lao_top25_uncertainty_plot,
  width = 6.5,
  height = 7,
  dpi = 600,
  bg = "white"
)

ggsave(
  "outputs/lao_top25_uncertainty_map_professional.pdf",
  lao_top25_uncertainty_plot,
  width = 6.5,
  height = 7,
  bg = "white"
)

# ------------------------------------------------------------
# 5. Save top 25% consensus outputs
# ------------------------------------------------------------

write_csv(
  st_drop_geometry(lao_top25_consensus_map),
  "outputs/lao_top25_consensus_uncertainty_results.csv"
)

st_write(
  lao_top25_consensus_map,
  "outputs/lao_top25_consensus_uncertainty_map.gpkg",
  delete_dsn = TRUE
)
