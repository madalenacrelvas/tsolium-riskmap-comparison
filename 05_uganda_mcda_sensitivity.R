# ============================================================
# 05. UGANDA MCDA SENSITIVITY ANALYSIS
# ============================================================
# Provenance: ADAPTED from the sensitivity approach in the MU
#   MCDA framework of Larkins et al. (2023), doi:10.1111/tmi.13917
#   (original sens() function; unpublished code available on
#   request from the authors, not redistributed here).
#   adjust_weights() reimplements the halve/double one-factor
#   re-weighting with renormalisation; scenario summaries and
#   threshold-proximity diagnostics are original to this
#   project.
#
# Prerequisites: R/01_uganda_prepare_data.R and R/02_uganda_mcda.R
#   (provides data_conflated with score/cat, weight_output, breaks)
# ============================================================

if (!exists("weight_output")) source("R/02_uganda_mcda.R")


# ------------------------------------------------------------
# 1. Keep original weights and original Fisher-Jenks breaks
# ------------------------------------------------------------

base_weights <- weight_output$weights %>%
  dplyr::select(fct, wt1) %>%
  tidyr::pivot_wider(
    names_from = fct,
    values_from = wt1
  )

base_breaks <- breaks$brks

base_breaks

# ------------------------------------------------------------
# 2. Function to rescale weights after changing one factor
# ------------------------------------------------------------

# ADAPTED from MU sens() in mcda_fns.R (Larkins et al. 2023):
# same halve/double one-factor scenarios; renormalisation here
# divides all weights by their sum after the change.
adjust_weights <- function(weights_df, factor_name, multiplier) {
  
  w_long <- weights_df %>%
    tidyr::pivot_longer(
      cols = everything(),
      names_to = "fct",
      values_to = "weight"
    )
  
  w_long <- w_long %>%
    mutate(
      weight_adj = if_else(
        fct == factor_name,
        weight * multiplier,
        weight
      ),
      weight_adj = weight_adj / sum(weight_adj)
    )
  
  w_wide <- w_long %>%
    dplyr::select(fct, weight_adj) %>%
    tidyr::pivot_wider(
      names_from = fct,
      values_from = weight_adj
    )
  
  return(w_wide)
}

# ------------------------------------------------------------
# 3. Create sensitivity scenarios
# ------------------------------------------------------------

factors <- c("pig", "toilet", "sub", "water", "pov")

scenarios <- expand.grid(
  factor = factors,
  multiplier = c(0.5, 2)
) %>%
  mutate(
    scenario = paste0(factor, "_x", multiplier)
  )

# Add baseline scenario
scenario_weights <- list(
  baseline = base_weights
)

for (i in seq_len(nrow(scenarios))) {
  
  scenario_weights[[scenarios$scenario[i]]] <- adjust_weights(
    weights_df = base_weights,
    factor_name = scenarios$factor[i],
    multiplier = scenarios$multiplier[i]
  )
}

# ------------------------------------------------------------
# 4. Function to calculate score and category for one scenario
# ------------------------------------------------------------

calculate_mcda_scenario <- function(data, weights, scenario_name) {
  
  data %>%
    st_drop_geometry() %>%
    mutate(
      scenario = scenario_name,
      score_scenario =
        pig * weights$pig +
        toilet * weights$toilet +
        sub * weights$sub +
        water * weights$water +
        pov * weights$pov,
      
      cat_scenario = cut(
        score_scenario,
        breaks = c(
          base_breaks[1],
          base_breaks[2],
          base_breaks[3],
          base_breaks[4] + 0.0001
        ),
        include.lowest = TRUE,
        labels = c("Low", "Medium", "High")
      ),
      
      cat_numeric = case_when(
        cat_scenario == "Low" ~ 1,
        cat_scenario == "Medium" ~ 2,
        cat_scenario == "High" ~ 3
      )
    ) %>%
    dplyr::select(
      ADM2_EN,
      ADM2_PCODE,
      ADM1_EN,
      scenario,
      score_scenario,
      cat_scenario,
      cat_numeric
    )
}

# ------------------------------------------------------------
# 5. Run all scenarios
# ------------------------------------------------------------

sensitivity_results <- bind_rows(
  lapply(
    names(scenario_weights),
    function(scn) {
      calculate_mcda_scenario(
        data = data_conflated,
        weights = scenario_weights[[scn]],
        scenario_name = scn
      )
    }
  )
)

# ------------------------------------------------------------
# 6. Summarise sensitivity by district
# ------------------------------------------------------------

sensitivity_summary <- sensitivity_results %>%
  group_by(ADM2_EN, ADM2_PCODE, ADM1_EN) %>%
  summarise(
    baseline_category = cat_scenario[scenario == "baseline"],
    baseline_score = score_scenario[scenario == "baseline"],
    
    score_mean = mean(score_scenario, na.rm = TRUE),
    score_sd = sd(score_scenario, na.rm = TRUE),
    
    category_sd = sd(cat_numeric, na.rm = TRUE),
    min_category = min(cat_numeric, na.rm = TRUE),
    max_category = max(cat_numeric, na.rm = TRUE),
    n_unique_categories = n_distinct(cat_scenario),
    
    n_category_changes =
      sum(cat_scenario != baseline_category, na.rm = TRUE),
    
    stable_category = if_else(
      n_unique_categories == 1,
      "Stable",
      "Changed"
    ),
    
    .groups = "drop"
  )

summary(sensitivity_summary$score_sd)
table(sensitivity_summary$stable_category)
table(sensitivity_summary$n_category_changes)

# ------------------------------------------------------------
# 7. Join sensitivity results back to map
# ------------------------------------------------------------

sensitivity_map <- data_conflated %>%
  dplyr::select(ADM2_EN, ADM2_PCODE, ADM1_EN, geometry) %>%
  left_join(
    sensitivity_summary,
    by = c("ADM2_EN", "ADM2_PCODE", "ADM1_EN")
  )

# ------------------------------------------------------------
# 8. Map category stability
# ------------------------------------------------------------

ggplot(sensitivity_map) +
  geom_sf(
    aes(fill = stable_category),
    color = "white",
    linewidth = 0.15
  ) +
  scale_fill_manual(
    values = c(
      "Stable" = "grey80",
      "Changed" = "pink"
    )
  ) +
  theme_void() +
  labs(
    title = "MCDA category stability across weight scenarios",
    fill = "Category stability"
  )

# ------------------------------------------------------------
# 9. Map score sensitivity
# ------------------------------------------------------------

ggplot(sensitivity_map) +
  geom_sf(
    aes(fill = score_sd),
    color = "white",
    linewidth = 0.15
  ) +
  scale_fill_viridis_c() +
  theme_void() +
  labs(
    title = "MCDA score sensitivity across weight scenarios",
    fill = "SD of score"
  )

# ------------------------------------------------------------
# 10. Histogram of MCDA scores with Fisher-Jenks cut-offs
# ------------------------------------------------------------

ggplot(
  data_conflated %>% st_drop_geometry(),
  aes(x = score)
) +
  geom_histogram(
    bins = 25,
    fill = "grey75",
    color = "white"
  ) +
  geom_vline(
    xintercept = base_breaks[2],
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = base_breaks[3],
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = base_breaks[4],
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = base_breaks[5],
    linetype = "dashed",
    linewidth = 1
  ) +
  theme_minimal() +
  labs(
    title = "Distribution of MCDA scores with Fisher-Jenks cut-offs",
    x = "MCDA risk score",
    y = "Number of districts"
  )

# ------------------------------------------------------------
# 11. Distance to nearest Fisher-Jenks cut-off
# ------------------------------------------------------------

thresholds <- c(base_breaks[2],base_breaks[3],base_breaks[4], base_breaks[5])

threshold_sensitivity <- data_conflated %>%
  st_drop_geometry() %>%
  mutate(
    distance_to_nearest_cutoff = pmin(
      abs(score - thresholds[1]),
      abs(score - thresholds[2])
    )
  ) %>%
  dplyr::select(
    ADM2_EN,
    ADM2_PCODE,
    score,
    cat,
    distance_to_nearest_cutoff
  )

summary(threshold_sensitivity$distance_to_nearest_cutoff)

# Districts closest to threshold
threshold_sensitivity %>%
  arrange(distance_to_nearest_cutoff) %>%
  head(15)

# ------------------------------------------------------------
# 12. Plot score vs distance to threshold
# ------------------------------------------------------------

ggplot(
  threshold_sensitivity,
  aes(
    x = score,
    y = distance_to_nearest_cutoff,
    color = cat
  )
) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_vline(
    xintercept = base_breaks[2],
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = base_breaks[3],
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = base_breaks[4],
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = base_breaks[5],
    linetype = "dashed"
  ) +
  theme_minimal() +
  labs(
    title = "District proximity to Fisher-Jenks classification thresholds",
    x = "MCDA risk score",
    y = "Distance to nearest threshold",
    color = "Risk category"
  )

# ------------------------------------------------------------
# 13. Risk-factor contribution analysis
# ------------------------------------------------------------

contribution_data <- data_conflated %>%
  st_drop_geometry() %>%
  mutate(
    pig_contribution = pig * base_weights$pig,
    toilet_contribution = toilet * base_weights$toilet,
    sub_contribution = sub * base_weights$sub,
    water_contribution = water * base_weights$water,
    pov_contribution = pov * base_weights$pov
  )

# Average contribution by category
contribution_summary <- contribution_data %>%
  group_by(cat) %>%
  summarise(
    pig = mean(pig_contribution, na.rm = TRUE),
    toilet = mean(toilet_contribution, na.rm = TRUE),
    sub = mean(sub_contribution, na.rm = TRUE),
    water = mean(water_contribution, na.rm = TRUE),
    poverty = mean(pov_contribution, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = -cat,
    names_to = "risk_factor",
    values_to = "mean_contribution"
  )

ggplot(
  contribution_summary,
  aes(
    x = cat,
    y = mean_contribution,
    fill = risk_factor
  )
) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Average weighted risk-factor contributions by MCDA category",
    x = "Risk category",
    y = "Mean weighted contribution",
    fill = "Risk factor"
  )

# ------------------------------------------------------------
# 14. Save sensitivity outputs
# ------------------------------------------------------------

write.csv(
  sensitivity_results,
  "outputs/uganda_mcda_sensitivity_all_scenarios.csv",
  row.names = FALSE
)

write.csv(
  sensitivity_summary,
  "outputs/uganda_mcda_sensitivity_summary.csv",
  row.names = FALSE
)

st_write(
  sensitivity_map,
  "outputs/uganda_mcda_sensitivity_map.gpkg",
  delete_dsn = TRUE
)



