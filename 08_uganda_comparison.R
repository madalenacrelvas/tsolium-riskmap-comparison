# ============================================================
# 08. UGANDA FRAMEWORK COMPARISON (MCDA vs LISA vs ICL-ILRI)
# ============================================================
# Provenance: ORIGINAL to this project. Pairwise Jaccard
#   agreement (original classifications + standardised
#   upper-10/20/25/30% rank thresholds) and Spearman rank
#   correlations between district-level risk scores.
#
# Inputs: outputs of scripts 02, 03 and 04.
# ============================================================

library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(gt)

source("R/utils_comparison.R")

# ------------------------------------------------------------
# 1. Read district-level result files
# ------------------------------------------------------------

# NOTE: scripts 02/03 keep the OCHA shapefile's upper-case field
# names (ADM2_EN etc.); script 04 uses lower-case. Harmonised to
# lower-case here so all three tables join on adm2_pcode.

mcda <- read_csv("outputs/uganda_district_mcda_risk.csv") %>%
  rename(
    adm2_name = ADM2_EN,
    adm2_pcode = ADM2_PCODE,
    adm1_name = ADM1_EN
  )

lisa <- read_csv("outputs/uganda_district_lisa_risk.csv") %>%
  rename(
    adm2_name = ADM2_EN,
    adm2_pcode = ADM2_PCODE,
    adm1_name = ADM1_EN
  )

icl <- read_csv("outputs/uganda_district_icl_ilri_risk_2016.csv")

# ------------------------------------------------------------
# 2. Prepare ICL-ILRI 2+ overlap definition
# ------------------------------------------------------------

icl <- icl %>%
  mutate(
    prop_2plus = prop_AB + prop_AC + prop_BC + prop_ABC,
    icl_high_original = prop_2plus >= 0.50
  )

 # ------------------------------------------------------------
# 3. Join all methods into one table
# ------------------------------------------------------------

uganda_compare <- mcda %>%
  dplyr::select(
    adm2_pcode,
    adm2_name,
    adm1_name,
    mcda_score = score,
    mcda_cat = cat
  ) %>%
  left_join(
    lisa %>%
      dplyr::select(
        adm2_pcode,
        lisa_score = score_any,
        lisa_cat = cat_any
      ),
    by = "adm2_pcode"
  ) %>%
  left_join(
    icl %>%
      dplyr::select(
        adm2_pcode,
        icl_score = icl_mean_risk,
        dominant_risk_bin,
        prop_2plus,
        icl_high_original
      ),
    by = "adm2_pcode"
  )

# ============================================================
# APPROACH 1: ORIGINAL METHOD CLASSIFICATIONS
# ============================================================

uganda_compare <- uganda_compare %>%
  mutate(
    mcda_high_original = mcda_cat %in% c("High", "Very high"),
    lisa_high_original = lisa_cat %in% c("High", "Very high")
  )

jaccard_original <- tibble(
  approach = "Original method classifications",
  comparison = c(
    "MCDA vs LISA",
    "MCDA vs ICL-ILRI",
    "LISA vs ICL-ILRI"
  ),
  jaccard_index = c(
    jaccard(uganda_compare$mcda_high_original, uganda_compare$lisa_high_original),
    jaccard(uganda_compare$mcda_high_original, uganda_compare$icl_high_original),
    jaccard(uganda_compare$lisa_high_original, uganda_compare$icl_high_original)
  )
)

# ============================================================
# APPROACH 2: EQUAL-RANK TOP 25%
# ============================================================

uganda_compare <- uganda_compare %>%
  mutate(
    mcda_high_top25 = top_prop(mcda_score, 0.25),
    lisa_high_top25 = top_prop(lisa_score, 0.25),
    icl_high_top25 = top_prop(icl_score, 0.25)
  )

jaccard_top25 <- tibble(
  approach = "Equal-rank top 25%",
  comparison = c(
    "MCDA vs LISA",
    "MCDA vs ICL-ILRI",
    "LISA vs ICL-ILRI"
  ),
  jaccard_index = c(
    jaccard(uganda_compare$mcda_high_top25, uganda_compare$lisa_high_top25),
    jaccard(uganda_compare$mcda_high_top25, uganda_compare$icl_high_top25),
    jaccard(uganda_compare$lisa_high_top25, uganda_compare$icl_high_top25)
  )
)

# ============================================================
# APPROACH 3: SENSITIVITY ANALYSIS
# TOP 10%, 20%, AND 30%
# ============================================================

thresholds <- c(0.10, 0.20, 0.30)

jaccard_sensitivity <- map_dfr(thresholds, function(p) {
  
  tmp <- uganda_compare %>%
    mutate(
      mcda_high = top_prop(mcda_score, p),
      lisa_high = top_prop(lisa_score, p),
      icl_high = top_prop(icl_score, p)
    )
  
  tibble(
    approach = paste0("Equal-rank top ", p * 100, "%"),
    threshold = p,
    comparison = c(
      "MCDA vs LISA",
      "MCDA vs ICL-ILRI",
      "LISA vs ICL-ILRI"
    ),
    jaccard_index = c(
      jaccard(tmp$mcda_high, tmp$lisa_high),
      jaccard(tmp$mcda_high, tmp$icl_high),
      jaccard(tmp$lisa_high, tmp$icl_high)
    )
  )
})

# ============================================================
# APPROACH 4: CONTINUOUS SCORE AGREEMENT
# SPEARMAN RANK CORRELATION
# ============================================================

spearman_results <- tibble(
  comparison = c(
    "MCDA vs LISA",
    "MCDA vs ICL-ILRI",
    "LISA vs ICL-ILRI"
  ),
  spearman_rho = c(
    cor(
      uganda_compare$mcda_score,
      uganda_compare$lisa_score,
      method = "spearman",
      use = "complete.obs"
    ),
    cor(
      uganda_compare$mcda_score,
      uganda_compare$icl_score,
      method = "spearman",
      use = "complete.obs"
    ),
    cor(
      uganda_compare$lisa_score,
      uganda_compare$icl_score,
      method = "spearman",
      use = "complete.obs"
    )
  )
)

# ------------------------------------------------------------
# 5. Combine and save analytical outputs
# ------------------------------------------------------------

jaccard_all <- bind_rows(
  jaccard_original,
  jaccard_top25,
  jaccard_sensitivity %>%
    dplyr::select(
      approach,
      comparison,
      jaccard_index
    )
)

write_csv(jaccard_all, "outputs/uganda_jaccard_comparison_results.csv")
write_csv(spearman_results, "outputs/uganda_spearman_score_comparison.csv")
write_csv(uganda_compare, "outputs/uganda_method_comparison_table.csv")

# View results
jaccard_all
spearman_results

# ============================================================
# NICE THESIS TABLES
# ============================================================

# ------------------------------------------------------------
# Table 1: Long Jaccard table
# ------------------------------------------------------------

jaccard_table <- jaccard_all %>%
  mutate(
    jaccard_index = round(jaccard_index, 3)
  ) %>%
  gt() %>%
  tab_header(
    title = "Agreement between Uganda risk-mapping methods",
    subtitle = "Pairwise Jaccard index comparison"
  ) %>%
  cols_label(
    approach = "Comparison approach",
    comparison = "Methods compared",
    jaccard_index = "Jaccard index"
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.title.font.size = 14,
    heading.subtitle.font.size = 12
  )

jaccard_table

gtsave(
  jaccard_table,
  "outputs/uganda_jaccard_table.html"
)

gtsave(
  jaccard_table,
  "outputs/uganda_jaccard_table.docx"
)

# ------------------------------------------------------------
# Table 2: Wide Jaccard table
# ------------------------------------------------------------

jaccard_wide_table <- jaccard_all %>%
  mutate(
    jaccard_index = round(jaccard_index, 3)
  ) %>%
  tidyr::pivot_wider(
    names_from = comparison,
    values_from = jaccard_index
  ) %>%
  gt() %>%
  tab_header(
    title = "Jaccard agreement across Uganda risk-mapping methods"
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

gtsave(
  jaccard_wide_table,
  "outputs/uganda_jaccard_wide_table.html"
)

gtsave(
  jaccard_wide_table,
  "outputs/uganda_jaccard_wide_table.docx"
)

# ------------------------------------------------------------
# Table 3: Spearman correlation table
# ------------------------------------------------------------

spearman_table <- spearman_results %>%
  mutate(
    spearman_rho = round(spearman_rho, 3)
  ) %>%
  gt() %>%
  tab_header(
    title = "Continuous agreement between Uganda risk scores",
    subtitle = "Spearman rank correlation between district-level scores"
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

gtsave(
  spearman_table,
  "outputs/uganda_spearman_table.html"
)

gtsave(
  spearman_table,
  "outputs/uganda_spearman_table.docx"
)

