# File: scripts/00_setup.R
# Run this first to install all packages

# Install all required packages
packages <- c(
  "tidyverse", "here", "janitor", "skimr", 
  "corrplot", "car", "emmeans", "knitr", 
  "kableExtra", "patchwork", "viridis"
)

# Install if missing
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
  }
}

# Load all packages
lapply(packages, library, character.only = TRUE)

# Set theme
theme_set(theme_minimal(base_size = 12))

cat("✓ All packages loaded!\n")
