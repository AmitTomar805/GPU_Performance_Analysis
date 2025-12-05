# INFO 6105 Final Project - Data Preparation
# Run after 01_load_and_explore.R

# Calculate derived variables and apply transformations
analysis_data <- raw_data %>%
  mutate(
    # Calculate response variables
    scheduling_latency = ifelse(!is.na(scheduled_time) & !is.na(creation_time),
                                scheduled_time - creation_time, NA),
    lifespan = ifelse(!is.na(deletion_time) & !is.na(scheduled_time),
                      deletion_time - scheduled_time, NA),
    
    # Log transformations to handle skewness (add 1 to handle zeros)
    log_latency = log(scheduling_latency + 1),
    log_lifespan = log(lifespan + 1),
    
    # Create density level categories with proper ordering
    density_level = case_when(
      max_instance_per_node == -1 ~ "Unlimited",
      max_instance_per_node <= 4 ~ "Low",
      max_instance_per_node <= 8 ~ "Medium",
      TRUE ~ "High"
    ),
    density_level = factor(density_level, levels = c("Low", "Medium", "High", "Unlimited"))
  ) %>%
  # Remove negative values (data quality issue)
  filter(
    is.na(scheduling_latency) | scheduling_latency >= 0,
    is.na(lifespan) | lifespan >= 0
  )

# Identify top 4 apps for One-Way ANOVA
top_apps <- names(sort(table(analysis_data$app_name), decreasing = TRUE)[1:4])
cat("Top 4 Applications:", paste(top_apps, collapse = ", "), "\n\n")

# Create analysis-specific subsets
# 1. Multiple Linear Regression data
mlr_data <- analysis_data %>%
  filter(!is.na(log_latency),
         !is.na(cpu_request),
         !is.na(memory_request),
         !is.na(disk_request),
         !is.na(rdma_request)) %>%
  select(scheduling_latency, log_latency, 
         cpu_request, memory_request, disk_request, rdma_request, role)

# 2. One-Way ANOVA data (top 4 apps)
anova1_data <- analysis_data %>%
  filter(app_name %in% top_apps,
         !is.na(log_lifespan)) %>%
  select(lifespan, log_lifespan, app_name) %>%
  mutate(app_name = factor(app_name))

# 3. Two-Way ANOVA data
anova2_data <- analysis_data %>%
  filter(!is.na(log_latency),
         !is.na(density_level),
         !is.na(role)) %>%
  select(scheduling_latency, log_latency, role, density_level) %>%
  mutate(role = factor(role))

# Print summary of each subset
cat("Dataset Summaries:\n")
cat("==================\n")
cat("MLR Data:", nrow(mlr_data), "observations\n")
cat("One-Way ANOVA Data:", nrow(anova1_data), "observations across", 
    length(top_apps), "apps\n")
cat("Two-Way ANOVA Data:", nrow(anova2_data), "observations\n")
cat("  - Roles:", paste(levels(anova2_data$role), collapse = ", "), "\n")
cat("  - Density Levels:", paste(levels(anova2_data$density_level), collapse = ", "), "\n")

# Check transformation effect on skewness
cat("\nTransformation Effect (Skewness Check):\n")
cat("Raw Latency - Mean:", round(mean(mlr_data$scheduling_latency), 2), 
    "Median:", round(median(mlr_data$scheduling_latency), 2), "\n")
cat("Log Latency - Mean:", round(mean(mlr_data$log_latency), 2),
    "Median:", round(median(mlr_data$log_latency), 2), "\n")

# Save processed data
dir.create(here("data", "processed"), recursive = TRUE, showWarnings = FALSE)
save(analysis_data, mlr_data, anova1_data, anova2_data, top_apps,
     file = here("data", "processed", "analysis_ready.RData"))

cat("\n✓ Data preparation complete")
cat("\n✓ Saved to data/processed/analysis_ready.RData\n")