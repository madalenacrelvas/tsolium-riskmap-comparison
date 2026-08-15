# ============================================================
# 01. UGANDA DATA PREPARATION (shared by MCDA and LISA)
# ============================================================
# Provenance: ORIGINAL to this project (MSc thesis, Imperial
#   College London, 2026). Prepares 2016 Uganda DHS cluster
#   risk factors for district (ADM2)-level analysis.
#   In the thesis workflow this preparation was originally
#   duplicated in the MCDA and LISA scripts; it is factored
#   out here so both source the identical prepared objects.
#
# Inputs  (see README "Data requirements"):
#   data/cluster_risk.csv          - DHS cluster-level risk factors
#   data/UGGE7AFL.shp              - DHS GPS cluster locations (2016)
#   data/uga_admbnda_adm2_ubos_20200824.shp - OCHA/UBOS ADM2 (2020)
#   data/HydroLAKES_polys_v10.shp  - HydroLAKES water bodies
#
# Provides: data_conflated (ADM2 polygons + risk factors, raw
#   weighted proportions, NOT normalised), uganda_lakes_clip
# ============================================================

library(sf)
library(dplyr)
library(readr)
library(tidyr)
library(tibble)

# 1. Read files
# ------------------------------------------------------------

cluster_risk <- read_csv("data/cluster_risk.csv")
gps <- st_read("data/UGGE7AFL.shp")
districts <- st_read("data/uga_admbnda_adm2_ubos_20200824.shp")

# ------------------------------------------------------------
# 2. Join DHS cluster risk table to DHS GPS points
# ------------------------------------------------------------

cluster_sf <- gps %>%
  mutate(
    cluster_id = as.numeric(DHSCLUST)
  ) %>%
  left_join(
    cluster_risk,
    by = "cluster_id"
  ) %>%
  filter(
    !is.na(prop_pig_owning),
    !is.na(prop_poverty),
    !is.na(prop_rural),
    !is.na(prop_unimproved_water),
    !is.na(prop_unimproved_sanitation)
  )


# ------------------------------------------------------------
# 3. Assign each DHS cluster to ADM2 district
# ------------------------------------------------------------

cluster_sf <- st_transform(cluster_sf, st_crs(districts))

clusters_district <- st_join(
  cluster_sf,
  districts %>%
    dplyr::select(ADM2_EN, ADM2_PCODE, ADM1_EN),
  join = st_within,
  left = TRUE
)

# Check unmatched clusters
sum(is.na(clusters_district$ADM2_PCODE))

# ------------------------------------------------------------
# 4. Assign unmatched/displaced clusters to nearest district
# ------------------------------------------------------------

missing_clusters <- clusters_district %>%
  filter(is.na(ADM2_PCODE))

matched_clusters <- clusters_district %>%
  filter(!is.na(ADM2_PCODE))

if (nrow(missing_clusters) > 0) {
  
  nearest_id <- st_nearest_feature(
    missing_clusters,
    districts
  )
  
  nearest_district_info <- districts[nearest_id, ] %>%
    st_drop_geometry() %>%
    dplyr::select(ADM2_EN, ADM2_PCODE, ADM1_EN)
  
  missing_fixed <- missing_clusters %>%
    dplyr::select(-ADM2_EN, -ADM2_PCODE, -ADM1_EN) %>%
    bind_cols(nearest_district_info)
  
  clusters_district <- bind_rows(
    matched_clusters,
    missing_fixed
  )
}

# Final check
sum(is.na(clusters_district$ADM2_PCODE))

# ------------------------------------------------------------
# 5. Aggregate cluster values to district averages
# ------------------------------------------------------------
# Names match the original MCDA code:
# pig, toilet, sub, pov, water

district_values <- clusters_district %>%
  st_drop_geometry() %>%
  group_by(ADM2_EN, ADM2_PCODE, ADM1_EN) %>%
  summarise(
    n_clusters = n(),
    total_households = sum(n_households, na.rm = TRUE),
    
    pig = weighted.mean(prop_pig_owning, n_households, na.rm = TRUE),
    toilet = weighted.mean(prop_unimproved_sanitation, n_households, na.rm = TRUE),
    sub = weighted.mean(prop_rural, n_households, na.rm = TRUE),
    pov = weighted.mean(prop_poverty, n_households, na.rm = TRUE),
    water = weighted.mean(prop_unimproved_water, n_households, na.rm = TRUE),
    
    .groups = "drop"
  )

# ------------------------------------------------------------
# 6. Join district averages to district polygons
# ------------------------------------------------------------

data_conflated <- districts %>%
  left_join(
    district_values,
    by = c("ADM2_EN", "ADM2_PCODE", "ADM1_EN")
  )

# Check districts with no DHS cluster assigned
sum(is.na(data_conflated$pig))

# If districts have no clusters at all, they cannot be fixed by nearest-cluster assignment.
# Impute only these district-level missing values using nearest district with data.

missing_districts <- data_conflated %>%
  filter(is.na(pig))

available_districts <- data_conflated %>%
  filter(!is.na(pig))

if (nrow(missing_districts) > 0) {
  
  nearest_district_id <- st_nearest_feature(
    missing_districts,
    available_districts
  )
  
  nearest_values <- available_districts[nearest_district_id, ] %>%
    st_drop_geometry() %>%
    dplyr::select(
      pig,
      toilet,
      sub,
      pov,
      water,
      n_clusters,
      total_households
    )
  
  missing_fixed_districts <- missing_districts %>%
    dplyr::select(
      -pig,
      -toilet,
      -sub,
      -pov,
      -water,
      -n_clusters,
      -total_households
    ) %>%
    bind_cols(nearest_values) %>%
    mutate(
      n_clusters = 0,
      total_households = 0
    )
  
  data_conflated <- bind_rows(
    available_districts,
    missing_fixed_districts
  )
}

# Final NA checks
sum(is.na(data_conflated$pig))
sum(is.na(data_conflated$toilet))
sum(is.na(data_conflated$sub))
sum(is.na(data_conflated$pov))
sum(is.na(data_conflated$water))

# ------------------------------------------------------------
# 7. Lake polygons for mapping
# ------------------------------------------------------------

lakes <- st_read("data/HydroLAKES_polys_v10.shp")

lakes <- st_transform(lakes, st_crs(data_conflated))

# Uganda national outline from district polygons
uganda_boundary <- st_union(data_conflated)

# Keep only lakes intersecting Uganda
uganda_lakes <- st_filter(
  lakes,
  uganda_boundary,
  .predicate = st_intersects
)

# Clip lakes to Uganda
uganda_lakes_clip <- st_intersection(
  uganda_lakes,
  uganda_boundary
)
