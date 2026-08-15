# Comparison of Spatial Risk-Mapping Approaches for Identifying *Taenia solium* Hotspots in Uganda and the Lao People's Democratic Republic

Analysis code for an MSc Epidemiology dissertation (Imperial College London,
School of Public Health, 2026). The project cross-applies three published
*T. solium* spatial risk-mapping frameworks — the ICL–ILRI kriging framework
(originally developed for Uganda) and the Murdoch University (MU) MCDA and
LISA frameworks (originally developed for Lao PDR) — to the country each was
*not* developed for, and quantifies their agreement using Jaccard indices,
Spearman rank correlations, threshold sensitivity analyses, and consensus /
uncertainty mapping. An exploratory PCA-based risk-factor weighting of the
ICL–ILRI framework is also included.

All analyses were performed in **R 4.5.2**.

## Repository structure

```
R/
  00_packages.R                    Install/load required packages
  01_uganda_prepare_data.R         DHS clusters -> ADM2 districts (shared prep)
  02_uganda_mcda.R                 MU MCDA framework applied to Uganda
  03_uganda_lisa.R                 MU LISA (Getis-Ord Gi*) applied to Uganda
  04_uganda_icl_ilri_to_districts.R  ICL-ILRI Uganda surface -> ADM2 averages
  05_uganda_mcda_sensitivity.R     MCDA weight-scenario sensitivity analysis
  06_lao_kriging.R                 Variogram fitting + ordinary kriging (Lao PDR)
  07_lao_icl_ilri_pca.R            ICL-ILRI classification + exploratory PCA
  08_uganda_comparison.R           Jaccard / Spearman comparison (Uganda)
  09_lao_comparison.R              Jaccard / Spearman comparison (Lao PDR)
  10_uganda_consensus.R            Consensus & uncertainty maps (Uganda)
  11_lao_consensus.R               Consensus & uncertainty maps (Lao PDR)
  utils_comparison.R               Shared helpers (Jaccard index, rank threshold)
data/       Input data (not redistributed - see below)
external/   Third-party code obtained from original authors (not redistributed)
outputs/    Generated results, figures and tables (not tracked)
```

## How to run

Create the untracked folders first: `data/`, `external/`, `outputs/`.

Scripts are numbered in run order. Later scripts check for the objects they
need and source their prerequisites automatically, so each can also be run
standalone from the repository root:

| Step | Script | Requires |
|------|--------|----------|
| 1 | `00_packages.R` | — |
| 2 | `01_uganda_prepare_data.R` | Uganda input data |
| 3 | `02_uganda_mcda.R` | step 2 |
| 4 | `03_uganda_lisa.R` | step 2 |
| 5 | `04_uganda_icl_ilri_to_districts.R` | ICL–ILRI Uganda surface |
| 6 | `05_uganda_mcda_sensitivity.R` | step 3 |
| 7 | `06_lao_kriging.R` | Lao input data + ICL–ILRI functions file |
| 8 | `07_lao_icl_ilri_pca.R` | step 7 |
| 9 | `08_uganda_comparison.R` | steps 3–5 |
| 10 | `09_lao_comparison.R` | step 8 + MU Lao results |
| 11 | `10_uganda_consensus.R` | step 9 |
| 12 | `11_lao_consensus.R` | step 10 |

## Data requirements

No input data are redistributed in this repository, in line with the
providers' terms of use. Place the following in `data/`:

| File | Description | Source / access |
|------|-------------|-----------------|
| `cluster_risk.csv` | 2016 Uganda DHS cluster-level weighted proportions of the five risk factors (pig ownership hv246o, poverty hv270, rurality hv025, unimproved water hv201, unimproved sanitation hv205) | Derived from the 2016 Uganda DHS household recode; register and request at [dhsprogram.com](https://dhsprogram.com) |
| `UGGE7AFL.shp` (+ sidecars) | 2016 Uganda DHS GPS cluster locations | DHS Program (separate GPS dataset request) |
| `uga_admbnda_adm2_ubos_20200824.shp` (+ sidecars) | Uganda ADM2 administrative boundaries (UBOS, 2020) | [HDX / OCHA](https://data.humdata.org/dataset/cod-ab-uga) |
| `HydroLAKES_polys_v10.shp` (+ sidecars) | Lake polygons for map overlays | [hydrosheds.org](https://www.hydrosheds.org/products/hydrolakes) |
| `lao_final.rds` | Lao PDR village polygons with 2011 Agricultural Census pig ownership and 2015 Population & Housing Census sanitation and poverty | Lao Statistics Bureau census data, harmonised as in the ICL–ILRI Lao application; not publicly redistributable |
| `UGA_PCCrisk_master.Rda` / `.csv` | ICL–ILRI Uganda risk surface (Ngwili et al. 2023) | Produced by the ICL–ILRI authors' published workflow |
| `lao_risk_results_MU.xlsx` | MU MCDA/LISA village-level results for Lao PDR | Produced with the MU framework (Larkins et al. 2023) |
| `lao_pcc_risk_results_ICLILRI.xlsx` | Village-level ICL–ILRI results for Lao PDR | Output of `07_lao_icl_ilri_pca.R` |
| `AHPmatrix.csv` | AHP pairwise comparison matrix for MCDA weights | From the MU framework (Larkins et al. 2023) |

Additionally, place the ICL–ILRI authors' functions file
(`Malawi_TS_PCCriskmapping_Functions.R`, providing
`create_grid_and_geodata_sf()`) in `external/`.

## Attribution

This repository adapts two published *T. solium* risk-mapping frameworks.
Adapted material is marked at three levels: this section, a provenance
header in every script, and inline comments on adapted functions. Scripts
and functions not listed below are original to this project.

**Murdoch University (MU) frameworks — Larkins et al.**

- MCDA: Larkins A, Bruce M, Phetsouvanh R, Ash A. *Risk mapping for Taenia
  solium: Applying multicriteria decision analysis in Lao PDR.* Trop Med Int
  Health. 2023;28(9):736–41. doi:10.1111/tmi.13917
- LISA: Larkins A, Bruce M, Ash A. *A Spatial Autocorrelation Method for
  Taenia solium Risk Mapping: The Case of Lao PDR.* Trop Med Infect Dis.
  2023;8(4):221. doi:10.3390/tropicalmed8040221

The original MU code is unpublished and was obtained from the authors; it is
**not redistributed** here and is available on request from Larkins et al.
`02_uganda_mcda.R` (AHP weighting, correlation adjustment, weighted linear
combination, Fisher–Jenks classification, weight sensitivity approach) and
`03_uganda_lisa.R` (queen-contiguity hotspot scoring) are adaptations of that
code to Uganda DHS district-level data; each script's header documents the
specific modifications (input data structure, |Kendall tau| correlation
screening, 5-category classification, and use of `local_gstar()` for all
factors because district-level inputs are continuous proportions).

**ICL–ILRI framework — Ngwili et al.**

- Ngwili N, Sentamu DN, Korir M, Adriko M, Beinamaryo P, Dione MM, et al.
  *Spatial and temporal distribution of Taenia solium and its risk factors in
  Uganda.* Int J Infect Dis. 2023;129:274–84. doi:10.1016/j.ijid.2023.02.001

`06_lao_kriging.R` and sections 1–9 of `07_lao_icl_ilri_pca.R` adapt the
ICL–ILRI workflow (ordinary kriging of risk-factor surfaces, 66th-percentile
binary thresholds, and overlap classification) to Lao PDR village data, and
depend on the authors' `create_grid_and_geodata_sf()` function (obtained from
the ICL–ILRI authors' repository; not redistributed here).

## Reuse

Code original to this project may be reused for academic purposes with
citation of the dissertation. Functions adapted from the MU and ICL–ILRI
frameworks remain subject to the original authors' permissions — contact
those authors before reusing the adapted components outside this analysis.

## Citation

> Madalena Relvas. *Comparison of Spatial Risk-Mapping Approaches for Identifying
> Taenia solium Hotspots in Uganda and the Lao People's Democratic Republic.*
> MSc Epidemiology dissertation, Imperial College London; 2026.
> Code: https://github.com/madalenacrelvas/tsolium-riskmap-comparison
