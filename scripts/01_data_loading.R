# File: scripts/01_load_and_explore.R

# Make sure tidyverse is installed and loaded
if (!require("tidyverse")) {
  install.packages("tidyverse")
  library(tidyverse)
}

if (!require("here")) {
  install.packages("here")
  library(here)
}

# Load the data
data_path <- here("data", "raw", "disaggregated_DLRM_trace.csv")

if (!file.exists(data_path)) {
  stop("
  Data file not found!
  Please download disaggregated_DLRM_trace.csv from:
  https://github.com/alibaba/clusterdata/tree/master/cluster-trace-gpu-v2025
  And place it in: data/raw/
  ")
}

# Load the dataset
cat("Loading data...\n")
raw_data <- read.csv(data_path)  # Using base R read.csv instead

# Get basic info about the dataset
cat("\nDataset Overview:\n")
cat("Total Instances:", format(nrow(raw_data), big.mark = ","), "\n")
cat("Number of Variables:", ncol(raw_data), "\n")
cat("CN Nodes:", sum(raw_data$role == "CN", na.rm = TRUE), "\n")
cat("HN Nodes:", sum(raw_data$role == "HN", na.rm = TRUE), "\n")
cat("Unique Applications:", length(unique(raw_data$app_name)), "\n")

# Look at the structure
cat("\nData Structure:\n")
str(raw_data)

# Check for missing values
cat("\nChecking Missing Values:\n")
missing_counts <- colSums(is.na(raw_data))
missing_df <- data.frame(
  Variable = names(missing_counts),
  Missing = missing_counts,
  Percent = round(missing_counts/nrow(raw_data)*100, 1)
)
missing_df <- missing_df[missing_df$Missing > 0, ]
print(missing_df)

# Get summary statistics for numerical variables
cat("\nSummary Statistics:\n")
summary(raw_data[, c("cpu_request", "memory_request", "disk_request", "rdma_request")])

