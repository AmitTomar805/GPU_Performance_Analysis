# INFO 6105 Final Project - Data Loading and Exploration
# Run after 00_setup.R

# Load data
data_path <- here("data", "raw", "disaggregated_DLRM_trace.csv")

if (!file.exists(data_path)) {
  stop("Data file not found! Place disaggregated_DLRM_trace.csv in data/raw/")
}

raw_data <- read.csv(data_path)

# Quick overview
cat("Dataset Overview\n")
cat("================\n")
cat("Total Instances:", format(nrow(raw_data), big.mark = ","), "\n")
cat("Variables:", ncol(raw_data), "\n")
cat("CN Nodes:", sum(raw_data$role == "CN"), "\n")
cat("HN Nodes:", sum(raw_data$role == "HN"), "\n")
cat("Unique Apps:", length(unique(raw_data$app_name)), "\n\n")

# Check structure
cat("Variable Types:\n")
str(raw_data)

# Missing values summary
cat("\nMissing Values:\n")
missing <- colSums(is.na(raw_data))
missing_pct <- round(missing / nrow(raw_data) * 100, 1)
missing_df <- data.frame(
  Variable = names(missing),
  Count = missing,
  Percent = missing_pct
)
print(missing_df[missing_df$Count > 0, ])

# Summary stats for key numeric variables
cat("\nKey Variable Summary:\n")
summary(raw_data[, c("cpu_request", "memory_request", "disk_request", "rdma_request")])

# Check response variable distributions (important for transformations)
cat("\nResponse Variable Distributions:\n")
cat("Scheduling Latency will be calculated from: scheduled_time - creation_time\n")
cat("Lifespan will be calculated from: deletion_time - scheduled_time\n")

cat("\n✓ Data loaded successfully as 'raw_data'\n")