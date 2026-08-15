# ============================================================
# 09. LAO PDR FRAMEWORK COMPARISON (MCDA vs LISA vs ICL-ILRI)
# ============================================================
# Provenance: ORIGINAL to this project. Village-level pairwise
#   Jaccard agreement and Spearman rank correlations.
#
# Inputs:
#   data/lao_risk_results_MU.xlsx - MU MCDA/LISA village
#     results for Lao PDR (produced with the MU framework of
#     Larkins et al. 2023; see README).
#   data/lao_pcc_risk_results_ICLILRI.xlsx - village-level
#     ICL-ILRI results from script 07.
# ============================================================

library(dplyr)
library(readr)
library(readxl)
library(tidyr)
library(purrr)
library(gt)

source("R/utils_comparison.R")

# ------------------------------------------------------------
# 1. Read files
# ------------------------------------------------------------

lao_results <- read_excel("data/lao_risk_results_MU.xlsx")
pcc <- read_excel("data/lao_pcc_risk_results_ICLILRI.xlsx")

# ------------------------------------------------------------
# 2. Prepare PCC / ICL-ILRI high-risk definition
# ------------------------------------------------------------

pcc <- pcc %>%
  mutate(
    pcc_score = as.numeric(pcc_risk_class),
    pcc_high_original = pcc_risk_class %in% c(4, 5, 6, 7)
  )

# ------------------------------------------------------------
# 3. Join methods into one village-level table
# ------------------------------------------------------------

lao_compare <- lao_results %>%
  dplyr::select(
    uuid,
    uucne,
    mcda_score = w_mcda_score,
    mcda_cat = w_mcda_cat,
    lisa_score = w_lisa_score,
    lisa_cat = w_lisa_cat
  ) %>%
  left_join(
    pcc %>%
      dplyr::select(
        uuid,
        pcc_score,
        pcc_risk_class,
        pcc_risk_label,
        prop_2plus,
        pcc_high_original
      ),
    by = "uuid"
  )

# ------------------------------------------------------------
# ============================================================
# APPROACH 1: ORIGINAL METHOD CLASSIFICATIONS
# ============================================================

lao_compare <- lao_compare %>%
  mutate(
    mcda_high_original = mcda_cat %in% c("High", "Very high"),
    lisa_high_original = lisa_cat %in% c("High", "Very high")
  )

jaccard_original <- tibble(
  approach = "Original method classifications",
  comparison = c("MCDA vs LISA", "MCDA vs ICL-ILRI", "LISA vs ICL-ILRI"),
  jaccard_index = c(
    jaccard(lao_compare$mcda_high_original, lao_compare$lisa_high_original),
    jaccard(lao_compare$mcda_high_original, lao_compare$pcc_high_original),
    jaccard(lao_compare$lisa_high_original, lao_compare$pcc_high_original)
  )
)

# ============================================================
# APPROACH 2: EQUAL-RANK TOP 25%
# ============================================================

lao_compare <- lao_compare %>%
  mutate(
    mcda_high_top25 = top_prop(mcda_score, 0.25),
    lisa_high_top25 = top_prop(lisa_score, 0.25),
    pcc_high_top25 = top_prop(pcc_score, 0.25)
  )

jaccard_top25 <- tibble(
  approach = "Equal-rank top 25%",
  comparison = c("MCDA vs LISA", "MCDA vs ICL-ILRI", "LISA vs ICL-ILRI"),
  jaccard_index = c(
    jaccard(lao_compare$mcda_high_top25, lao_compare$lisa_high_top25),
    jaccard(lao_compare$mcda_high_top25, lao_compare$pcc_high_top25),
    jaccard(lao_compare$lisa_high_top25, lao_compare$pcc_high_top25)
  )
)

# ============================================================
# APPROACH 3: SENSITIVITY ANALYSIS
# TOP 10%, 20%, AND 30%
# ============================================================

thresholds <- c(0.10, 0.20, 0.30)

jaccard_sensitivity <- map_dfr(thresholds, function(p) {
  
  tmp <- lao_compare %>%
    mutate(
      mcda_high = top_prop(mcda_score, p),
      lisa_high = top_prop(lisa_score, p),
      pcc_high = top_prop(pcc_score, p)
    )
  
  tibble(
    approach = paste0("Equal-rank top ", p * 100, "%"),
    threshold = p,
    comparison = c("MCDA vs LISA", "MCDA vs ICL-ILRI", "LISA vs ICL-ILRI"),
    jaccard_index = c(
      jaccard(tmp$mcda_high, tmp$lisa_high),
      jaccard(tmp$mcda_high, tmp$pcc_high),
      jaccard(tmp$lisa_high, tmp$pcc_high)
    )
  )
})

# ============================================================
# APPROACH 4: SPEARMAN RANK CORRELATION
# ============================================================

spearman_results <- tibble(
  comparison = c("MCDA vs LISA", "MCDA vs ICL-ILRI", "LISA vs ICL-ILRI"),
  spearman_rho = c(
    cor(lao_compare$mcda_score, lao_compare$lisa_score,
        method = "spearman", use = "complete.obs"),
    cor(lao_compare$mcda_score, lao_compare$pcc_score,
        method = "spearman", use = "complete.obs"),
    cor(lao_compare$lisa_score, lao_compare$pcc_score,
        method = "spearman", use = "complete.obs")
  )
)

# ------------------------------------------------------------
# 5. Combine and save analytical outputs
# ------------------------------------------------------------

jaccard_all <- bind_rows(
  jaccard_original,
  jaccard_top25,
  jaccard_sensitivity %>%
    dplyr::select(approach, comparison, jaccard_index)
)

write_csv(jaccard_all, "outputs/lao_village_jaccard_comparison_results.csv")
write_csv(spearman_results, "outputs/lao_village_spearman_score_comparison.csv")
write_csv(lao_compare, "outputs/lao_village_method_comparison_table.csv")

jaccard_all
spearman_results

# ============================================================
# NICE THESIS TABLES
# ============================================================

jaccard_wide_table <- jaccard_all %>%
  mutate(jaccard_index = round(jaccard_index, 3)) %>%
  pivot_wider(
    names_from = comparison,
    values_from = jaccard_index
  ) %>%
  gt() %>%
  tab_header(
    title = "Jaccard agreement across Lao village-level risk-mapping methods"
  ) %>%
  cols_label(
    approach = "Approach",
    `MCDA vs LISA` = "MCDA vs LISA",
    `MCDA vs ICL-ILRI` = "MCDA vs ICL-ILRI",
    `LISA vs ICL-ILRI` = "LISA vs ICL-ILRI"
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.title.font.size = 14
  )

jaccard_wide_table

gtsave(jaccard_wide_table, "outputs/lao_village_jaccard_wide_table.html")
gtsave(jaccard_wide_table, "outputs/lao_village_jaccard_wide_table.docx")

spearman_table <- spearman_results %>%
  mutate(spearman_rho = round(spearman_rho, 3)) %>%
  gt() %>%
  tab_header(
    title = "Continuous agreement between Lao village-level risk scores",
    subtitle = "Spearman rank correlation"
  ) %>%
  cols_label(
    comparison = "Methods compared",
    spearman_rho = "Spearman rho"
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.title.font.size = 14,
    heading.subtitle.font.size = 12
  )

spearman_table

gtsave(spearman_table, "outputs/lao_village_spearman_table.html")
gtsave(spearman_table, "outputs/lao_village_spearman_table.docx")

