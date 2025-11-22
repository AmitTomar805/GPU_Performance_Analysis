# 00_setup.R
# Purpose: Install and load all packages

# List of packages we need
packages <- c(
  "tidyverse",   # For data manipulation
  "here",        # For file paths
  "janitor",     # For cleaning names
  "skimr",       # For summaries
  "corrplot",    # For correlation plots
  "car",         # For regression
  "emmeans"      # For ANOVA
)

# Install function
install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Install all packages
sapply(packages, install_if_missing)

cat("✓ All packages ready!\n")