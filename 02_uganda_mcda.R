# ============================================================
# 02. UGANDA DISTRICT-LEVEL MCDA
# ============================================================
# Provenance: ADAPTED from the Murdoch University (MU) MCDA
#   T. solium risk-mapping framework of Larkins et al. (2023),
#   Trop Med Int Health 28(9):736-41, doi:10.1111/tmi.13917.
#   The original MU code (mcda_fns.R, mcda_tsol.R) is
#   unpublished and available on request from the authors;
#   it is NOT redistributed in this repository.
#
# Key adaptations from the original MU implementation:
#   * Input: 2016 Uganda DHS clusters aggregated to ADM2
#     districts (original: Lao PDR village census data read
#     from a PostgreSQL database).
#   * weights_mcda() is a rewrite of the MU weights():
#     - same AHP normalisation, weight derivation and
#       consistency ratio (Saaty RI = 1.11 retained);
#     - correlation adjustment uses |Kendall tau| in
#       (0.40, 0.80) (original tested the signed value);
#     - adjusted weights renormalised by wt1/sum(wt1).
#   * Fisher-Jenks classification extended from 3 categories
#     (Low/Medium/High) to 5 (1-Low ... 5-High).
#   * Risk factors min-max normalised to 0-1 before scoring
#     (range01), consistent with the MU approach of 0-1
#     normalised inputs.
#
# Prerequisite: R/01_uganda_prepare_data.R
#   (provides data_conflated and uganda_lakes_clip)
# ============================================================

library(sf)
library(dplyr)
library(readr)
library(tidyr)
library(tibble)
library(classInt)
library(ggplot2)

if (!exists("data_conflated")) source("R/01_uganda_prepare_data.R")

AHP <- read_csv("data/AHPmatrix.csv")

# 7. Normalise risk factors to 0–1
# ------------------------------------------------------------

range01 <- function(x) {
  if (max(x, na.rm = TRUE) == min(x, na.rm = TRUE)) {
    return(rep(0, length(x)))
  } else {
    return(
      (x - min(x, na.rm = TRUE)) /
        (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
    )
  }
}

data_conflated <- data_conflated %>%
  mutate(
    pig = range01(pig),
    toilet = range01(toilet),
    sub = range01(sub),
    pov = range01(pov),
    water = range01(water)
  )

# ------------------------------------------------------------
# 8. MCDA weights function
# ------------------------------------------------------------

# ADAPTED from MU weights() in mcda_fns.R (Larkins et al. 2023,
# doi:10.1111/tmi.13917; unpublished, available on request from the
# authors). Same AHP normalisation, eigenvector weights and CR
# (RI = 1.11); modifications: |Kendall tau| screening in (0.40, 0.80)
# and renormalisation by wt1/sum(wt1). See script header.
weights_mcda <- function(AHP, data_object) {
  
  normAHP <- AHP %>%
    mutate(across(-fct, ~ .x / sum(.x)))
  
  wt_raw <- normAHP %>%
    mutate(
      wt0 = rowMeans(dplyr::select(., -fct))
    ) %>%
    dplyr::select(fct, wt0)
  
  max_eigenvector <- sum(
    wt_raw$wt0 * colSums(dplyr::select(AHP, -fct))
  )
  
  n_factors <- nrow(AHP)
  CI <- (max_eigenvector - n_factors) / (n_factors - 1)
  
  RI <- 1.11
  CR <- CI / RI
  
  corr <- data_object %>%
    st_drop_geometry() %>%
    dplyr::select(pov, pig, sub, water, toilet) %>%
    cor(method = "kendall") %>%
    as.data.frame() %>%
    rownames_to_column("fct")
  
  wt <- wt_raw %>%
    left_join(corr, by = "fct") %>%
    rowwise() %>%
    mutate(
      corr_flag = any(
        abs(c_across(c(pov, pig, sub, water, toilet))) > 0.40 &
          abs(c_across(c(pov, pig, sub, water, toilet))) < 0.80
      ),
      wt1 = if_else(corr_flag, wt0 * 0.90, wt0)
    ) %>%
    ungroup() %>%
    mutate(
      wt1 = wt1 / sum(wt1)
    ) %>%
    dplyr::select(fct, wt0, wt1)
  
  return(
    list(
      weights = wt,
      consistency_ratio = CR,
      correlation_matrix = corr
    )
  )
}

weight_output <- weights_mcda(
  AHP = AHP,
  data_object = data_conflated
)

weight_output$weights
weight_output$consistency_ratio

# ------------------------------------------------------------
# 9. Calculate MCDA weighted linear risk score
# ------------------------------------------------------------

w <- weight_output$weights %>%
  dplyr::select(fct, wt1) %>%
  pivot_wider(
    names_from = fct,
    values_from = wt1
  )

data_conflated <- data_conflated %>%
  mutate(
    score =
      pig * w$pig +
      toilet * w$toilet +
      sub * w$sub +
      pov * w$pov +
      water * w$water
  )

summary(data_conflated$score)

# ------------------------------------------------------------
# 10. Fisher-Jenks classification
# ------------------------------------------------------------
# ADAPTED from the MU mcda() classification step (Larkins et al.
# 2023): same classInt::classIntervals(style = "fisher") approach,
# extended from 3 to 5 risk categories for the Uganda analysis.

breaks <- classIntervals(
  data_conflated$score,
  n = 5,
  style = "fisher",
  warnLargeN = FALSE
)

breaks$brks

data_conflated <- data_conflated %>%
  mutate(
    cat = cut(
      score,
      breaks = c(
        min(score, na.rm = TRUE),
        breaks$brks[2],
        breaks$brks[3],
        breaks$brks[4],
        breaks$brks[5],
        max(score, na.rm = TRUE) + 0.0001
      ),
      include.lowest = TRUE,
      labels = c("1 - Low", "2", "3", "4", "5 - High")
    )
  )

table(data_conflated$cat)

# ------------------------------------------------------------
# 11. Plot MCDA district risk map
# ------------------------------------------------------------
mcda_map <- ggplot(data = data_conflated) +
  geom_sf(
    aes(fill = cat),
    color = "grey90",
    linewidth = 0.12
  ) +
  
  geom_sf(
    data = uganda_lakes_clip,
    inherit.aes = FALSE,
    fill = "#d9edf7",
    color = "#b8d8e8",
    linewidth = 0.1
  ) +
  
  scale_fill_manual(
    values = c(
      "1 - Low" = "#ffffcc",
      "2" = "#ffeda0",
      "3" = "#feb24c",
      "4" = "#f03b20",
      "5 - High" = "#800026"
    ),
    na.value = "grey90",
    drop = FALSE,
    name = "Risk category"
  ) +
  
  coord_sf(expand = FALSE) +
  theme_void(base_size = 12) +
  theme(
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.45, "cm"),
    plot.margin = margin(10, 10, 10, 10)
  )

mcda_map


ggsave(
  "outputs/uganda_district_mcda_risk_map.png",
  mcda_map,
  width = 9,
  height = 7,
  dpi = 600
)

# ------------------------------------------------------------
# 12. Save outputs
# ------------------------------------------------------------

st_write(
  data_conflated,
  "outputs/uganda_district_mcda_risk.gpkg",
  delete_dsn = TRUE
)

write.csv(
  st_drop_geometry(data_conflated),
  "outputs/uganda_district_mcda_risk.csv",
  row.names = FALSE
)
