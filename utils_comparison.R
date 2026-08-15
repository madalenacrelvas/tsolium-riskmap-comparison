# ============================================================
# SHARED COMPARISON HELPERS
# ============================================================
# Provenance: ORIGINAL to this project. Used by scripts 08-11.
# ============================================================

# Pairwise Jaccard index between two logical high-risk vectors
jaccard <- function(a, b) {
  intersection <- sum(a & b, na.rm = TRUE)
  union <- sum(a | b, na.rm = TRUE)
  ifelse(union == 0, NA, intersection / union)
}

# TRUE for observations in the top `prop` of x (rank threshold)
top_prop <- function(x, prop = 0.25) {
  x >= quantile(x, probs = 1 - prop, na.rm = TRUE)
}
