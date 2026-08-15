# ============================================================
# 04. ICL-ILRI FRAMEWORK OUTPUT TO UGANDA ADM2 DISTRICTS
# ============================================================
# Provenance: ORIGINAL to this project. Aggregates the
#   published ICL-ILRI Uganda risk surface (Ngwili et al. 2023,
#   Int J Infect Dis 129:274-84, doi:10.1016/j.ijid.2023.02.001)
#   to ADM2 district level for comparison with the MU
#   frameworks. The ICL-ILRI surface itself is produced by the
#   authors' published workflow (see README).
#
# Note: the thesis workflow read a shapefile with lower-case
#   field names ("uga_admin2.shp"); here the OCHA/UBOS ADM2
#   shapefile is read directly and fields renamed, which is
#   equivalent.
# ============================================================

library(sf)
library(dplyr)
library(readr)
library(ggplot2)

sf::sf_use_s2(FALSE)

# ------------------------------------------------------------
# 1. Read ICL-ILRI output
# ------------------------------------------------------------

icl <- readRDS("data/UGA_PCCrisk_master.Rda")
# OR, if using the CSV:
# icl <- read_csv("data/UGA_PCCrisk_master.csv")

# ------------------------------------------------------------
# 2. Read Uganda ADM2 district shapefile
# ------------------------------------------------------------

districts <- st_read("data/uga_admbnda_adm2_ubos_20200824.shp") %>%
  st_make_valid() %>%
  rename(
    adm2_name = ADM2_EN,
    adm2_pcode = ADM2_PCODE,
    adm1_name = ADM1_EN
  )


# ------------------------------------------------------------
# 3. Keep 2016 valid risk grid cells only
# ------------------------------------------------------------

icl_2016 <- icl %>%
  mutate(
    year = as.character(year),
    risk_fact_bins = as.character(risk_fact_bins)
  ) %>%
  filter(
    year == "2016",
    !is.na(value),
    !is.na(risk_fact_bins)
  )

# Check number of valid cells
nrow(icl_2016)
summary(icl_2016$value)
table(icl_2016$risk_fact_bins)

# ------------------------------------------------------------
# 4. Convert coordinates to spatial points
# ------------------------------------------------------------

icl_points <- icl_2016 %>%
  st_as_sf(
    coords = c("x", "y"),
    crs = 4326,
    remove = FALSE
  )

icl_points <- st_transform(icl_points, st_crs(districts))

# ------------------------------------------------------------
# 5. Assign grid cells to ADM2 districts
# ------------------------------------------------------------

icl_district_points <- st_join(
  icl_points,
  districts %>%
    dplyr::select(adm2_name, adm2_pcode, adm1_name),
  join = st_within,
  left = TRUE
)

# Check unmatched cells
sum(is.na(icl_district_points$adm2_pcode))

# ------------------------------------------------------------
# 6. Assign unmatched points to nearest district
# ------------------------------------------------------------

missing_points <- icl_district_points %>%
  filter(is.na(adm2_pcode))

matched_points <- icl_district_points %>%
  filter(!is.na(adm2_pcode))

if (nrow(missing_points) > 0) {
  
  nearest_id <- st_nearest_feature(
    missing_points,
    districts
  )
  
  nearest_district_info <- districts[nearest_id, ] %>%
    st_drop_geometry() %>%
    dplyr::select(adm2_name, adm2_pcode, adm1_name)
  
  missing_fixed <- missing_points %>%
    dplyr::select(-adm2_name, -adm2_pcode, -adm1_name) %>%
    bind_cols(nearest_district_info)
  
  icl_district_points <- bind_rows(
    matched_points,
    missing_fixed
  )
}

# Final check
sum(is.na(icl_district_points$adm2_pcode))

# ------------------------------------------------------------
# 7. Aggregate ICL-ILRI risk to district averages
# ------------------------------------------------------------

icl_district_results <- icl_district_points %>%
  st_drop_geometry() %>%
  group_by(adm2_name, adm2_pcode, adm1_name) %>%
  summarise(
    n_grid_points = n(),
    icl_mean_risk = mean(value, na.rm = TRUE),
    icl_median_risk = median(value, na.rm = TRUE),
    icl_min_risk = min(value, na.rm = TRUE),
    icl_max_risk = max(value, na.rm = TRUE),
    
    prop_all_low = mean(risk_fact_bins == "all low", na.rm = TRUE),
    prop_A = mean(risk_fact_bins == "A", na.rm = TRUE),
    prop_B = mean(risk_fact_bins == "B", na.rm = TRUE),
    prop_C = mean(risk_fact_bins == "C", na.rm = TRUE),
    prop_AB = mean(risk_fact_bins == "AB", na.rm = TRUE),
    prop_AC = mean(risk_fact_bins == "AC", na.rm = TRUE),
    prop_BC = mean(risk_fact_bins == "BC", na.rm = TRUE),
    prop_ABC = mean(risk_fact_bins == "ABC", na.rm = TRUE),
    
    dominant_risk_bin = names(sort(table(risk_fact_bins), decreasing = TRUE))[1],
    
    .groups = "drop"
  )

# ------------------------------------------------------------
# 8. Join district averages back to polygons
# ------------------------------------------------------------

icl_district_map <- districts %>%
  left_join(
    icl_district_results,
    by = c("adm2_name", "adm2_pcode", "adm1_name")
  )

# Check districts without grid cells
sum(is.na(icl_district_map$icl_mean_risk))

# ------------------------------------------------------------
# 9. Save outputs
# ------------------------------------------------------------

write_csv(
  icl_district_results,
  "outputs/uganda_district_icl_ilri_risk_2016.csv"
)

st_write(
  icl_district_map,
  "outputs/uganda_district_icl_ilri_risk_2016.gpkg",
  delete_dsn = TRUE
)

# ------------------------------------------------------------
# 10. Optional quick map
# ------------------------------------------------------------

icl_map <- ggplot(icl_district_map) +
  geom_sf(
    aes(fill = icl_mean_risk),
    color = "white",
    linewidth = 0.15
  ) +
  theme_void() +
  labs(
    title = "ICL-ILRI T. solium risk Uganda ADM2, 2016",
    fill = "Mean risk"
  )

icl_map

