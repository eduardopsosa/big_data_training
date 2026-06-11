# ============================================================
# Main script
# Project: big_data_training
# ============================================================

# Packages required for the project
packages <- c(
  "data.table",
  "purrr",
  "parallel",
  "mirai",
  "sf",
  "terra",
  "arrow",
  "geoarrow",
  "duckdb"
)

# Install missing packages
missing_packages <- packages[!packages %in% rownames(installed.packages())]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

# Load packages
invisible(lapply(packages, library, character.only = TRUE))