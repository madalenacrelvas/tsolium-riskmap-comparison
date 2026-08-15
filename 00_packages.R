# ============================================================
# 00. PACKAGES
# ============================================================
# All analyses were run in R 4.5.2.
# Install any missing packages before running the pipeline.
# ============================================================

required_packages <- c(
  # Data handling
  "dplyr", "tidyr", "readr", "readxl", "tibble", "purrr",
  # Spatial
  "sf", "terra", "gstat", "rgeoda", "FNN",
  # Classification
  "classInt",
  # Figures and tables
  "ggplot2", "gt"
)

not_installed <- setdiff(required_packages, rownames(installed.packages()))
if (length(not_installed) > 0) install.packages(not_installed)

invisible(lapply(required_packages, require, character.only = TRUE))
