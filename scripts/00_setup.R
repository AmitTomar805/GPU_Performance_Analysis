# INFO 6105 Final Project - Setup Script
# Run this first before any other analysis

rm(list = ls())

# Core packages we actually need
packages <- c(
  "tidyverse", "here",
  "car", "emmeans", "broom",
  "corrplot", "patchwork", "scales"
)

# Install missing packages and load all
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Install multcomp without problematic dependencies
if (!require("multcomp", quietly = TRUE)) {
  install.packages("multcomp", dependencies = FALSE)
  library(multcomp)
}

# Global settings
theme_set(theme_minimal(base_size = 12))
options(digits = 4, scipen = 999, dplyr.summarise.inform = FALSE)

# Color palette for plots
project_colors <- c("#2E86AB", "#A23B72", "#F18F01", "#C73E1D")

cat("Setup complete!\n")
cat("R Version:", R.version.string, "\n")