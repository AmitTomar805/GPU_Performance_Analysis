# 01_data_loading.R
# Purpose: Load the Alibaba dataset

library(tidyverse)
library(here)

# First, we need to download the data
cat("
==================================
 INSTRUCTIONS TO GET DATA:
==================================
1. Go to: https://github.com/alibaba/clusterdata
2. Find: cluster-trace-gpu-v2025 folder
3. Download: disaggregated_DLRM_trace.csv
4. Put it in: data/raw/ folder
==================================
")

# Check if file exists
file_path <- here("data", "raw", "disaggregated_DLRM_trace.csv")

if (!file.exists(file_path)) {
  stop("Please download the data first and put in data/raw/ folder")
} else {
  # Load the data
  cat("Loading data...\n")
  data <- read_csv(file_path, show_col_types = FALSE)
  
  cat("✓ Data loaded successfully!\n")
  cat("Rows:", nrow(data), "\n")
  cat("Columns:", ncol(data), "\n")
  
  # Save a sample for testing
  sample_data <- head(data, 100)
  write_csv(sample_data, here("data", "processed", "sample_data.csv"))
}