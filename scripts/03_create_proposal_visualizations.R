# File: scripts/03_create_proposal_visualizations.R

# Load packages
library(tidyverse)
library(here)
library(patchwork)

# Load the cleaned data from Step 4
cat("Loading prepared data...\n")
analysis_data <- read.csv(here("data", "processed", "analysis_data.csv"))

# FIX: Set logical order for density levels RIGHT AFTER loading data
analysis_data$density_level <- factor(analysis_data$density_level,
                                      levels = c("Low", "Medium", "High", "Unlimited"))

# Check data loaded correctly
cat("Data loaded:", nrow(analysis_data), "rows\n")

# Create output directory for figures
dir.create(here("outputs", "figures"), recursive = TRUE, showWarnings = FALSE)

# Set consistent colors for all plots
colors <- c("#2E86AB", "#A23B72", "#F18F01", "#C73E1D")

# Get top 4 apps for ANOVA
top_apps <- names(sort(table(analysis_data$app_name), decreasing = TRUE)[1:4])
cat("Top 4 apps:", paste(top_apps, collapse = ", "), "\n\n")

# ============================================================
# REGRESSION VISUALIZATIONS (2 plots)
# ============================================================
cat("Creating regression visualizations...\n")

# Plot 1: Distribution of response variable
p1 <- analysis_data %>%
  filter(!is.na(scheduling_latency_clean)) %>%
  ggplot(aes(x = scheduling_latency_clean)) +
  geom_histogram(bins = 50, fill = colors[1], alpha = 0.8) +
  geom_vline(xintercept = median(analysis_data$scheduling_latency_clean, na.rm = TRUE),
             color = colors[2], linetype = "dashed", linewidth = 1) +  # Changed size to linewidth
  labs(
    title = "Distribution of Scheduling Latency",
    subtitle = "Response variable for regression analysis",
    x = "Scheduling Latency (seconds)",
    y = "Frequency"
  ) +
  theme_minimal()

ggsave(here("outputs", "figures", "01_regression_distribution.png"), 
       p1, width = 8, height = 5)

# Plot 2: Scatterplot matrix of predictors vs response
# Sample data to avoid overplotting
sample_data <- analysis_data %>%
  filter(!is.na(scheduling_latency_clean)) %>%
  sample_n(min(2000, n()))

# Create individual plots for each predictor
p2a <- ggplot(sample_data, aes(x = cpu_request, y = scheduling_latency_clean)) +
  geom_point(alpha = 0.3, color = colors[1]) +
  geom_smooth(method = "lm", color = colors[2]) +
  labs(title = "CPU Request", x = "CPU Cores", y = "Latency (sec)")

p2b <- ggplot(sample_data, aes(x = memory_request, y = scheduling_latency_clean)) +
  geom_point(alpha = 0.3, color = colors[1]) +
  geom_smooth(method = "lm", color = colors[2]) +
  labs(title = "Memory Request", x = "Memory (GB)", y = "Latency (sec)")

p2c <- ggplot(sample_data, aes(x = disk_request, y = scheduling_latency_clean)) +
  geom_point(alpha = 0.3, color = colors[1]) +
  geom_smooth(method = "lm", color = colors[2]) +
  labs(title = "Disk Request", x = "Disk (GB)", y = "Latency (sec)")

p2d <- ggplot(sample_data, aes(x = rdma_request, y = scheduling_latency_clean)) +
  geom_point(alpha = 0.3, color = colors[1]) +
  geom_smooth(method = "lm", color = colors[2]) +
  labs(title = "RDMA Request", x = "RDMA (%)", y = "Latency (sec)")

# Combine into one figure
p2 <- (p2a + p2b) / (p2c + p2d) +
  plot_annotation(
    title = "Resource Requests vs Scheduling Latency",
    subtitle = "Exploring linear relationships with potential predictors"
  )

ggsave(here("outputs", "figures", "02_regression_predictors.png"), 
       p2, width = 10, height = 8)

# ============================================================
# ONE-WAY ANOVA VISUALIZATIONS (2 plots)
# ============================================================
cat("Creating One-Way ANOVA visualizations...\n")

# Filter for top 4 apps
anova_data <- analysis_data %>%
  filter(app_name %in% top_apps, !is.na(lifespan_clean))

# Plot 3: Boxplot comparison
p3 <- anova_data %>%
  ggplot(aes(x = app_name, y = lifespan_clean, fill = app_name)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = colors) +
  coord_cartesian(ylim = c(0, quantile(anova_data$lifespan_clean, 0.95))) +
  labs(
    title = "Service Lifespan by Application Type",
    subtitle = "Comparing execution time across top 4 applications",
    x = "Application",
    y = "Lifespan (seconds)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(here("outputs", "figures", "03_anova_boxplot.png"), 
       p3, width = 8, height = 5)

# Plot 4: Mean comparison with error bars
anova_summary <- anova_data %>%
  group_by(app_name) %>%
  summarise(
    mean_lifespan = mean(lifespan_clean),
    se = sd(lifespan_clean) / sqrt(n()),
    n = n()
  )

p4 <- ggplot(anova_summary, aes(x = app_name, y = mean_lifespan, fill = app_name)) +
  geom_col(alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_lifespan - 1.96*se, ymax = mean_lifespan + 1.96*se),
                width = 0.2) +
  geom_text(aes(label = paste("n =", n)), y = 0, vjust = -1) +
  scale_fill_manual(values = colors) +
  labs(
    title = "Mean Lifespan with 95% Confidence Intervals",
    subtitle = "Statistical comparison across applications",
    x = "Application",
    y = "Mean Lifespan (seconds)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(here("outputs", "figures", "04_anova_means.png"), 
       p4, width = 8, height = 5)

# ============================================================
# TWO-WAY ANOVA VISUALIZATIONS (2 plots)
# ============================================================
cat("Creating Two-Way ANOVA visualizations...\n")

# Create twoway_data with properly ordered density levels
twoway_data <- analysis_data %>%
  filter(!is.na(scheduling_latency_clean), !is.na(density_level))

# Plot 5: Interaction plot
interaction_means <- twoway_data %>%
  group_by(role, density_level) %>%
  summarise(
    mean_latency = mean(scheduling_latency_clean),
    se = sd(scheduling_latency_clean) / sqrt(n()),
    .groups = "drop"
  )

p5 <- ggplot(interaction_means, aes(x = density_level, y = mean_latency, 
                                    color = role, group = role)) +
  geom_line(linewidth = 1.2) +  # Changed size to linewidth
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean_latency - se, ymax = mean_latency + se),
                width = 0.1) +
  scale_color_manual(values = colors[c(1,3)]) +
  labs(
    title = "Interaction Plot: Node Role × Deployment Density",
    subtitle = "Non-parallel lines indicate interaction effect",
    x = "Deployment Density",
    y = "Mean Scheduling Latency (seconds)",
    color = "Node Role"
  ) +
  theme_minimal()

ggsave(here("outputs", "figures", "05_twoway_interaction.png"), 
       p5, width = 8, height = 5)

# Plot 6: Grouped boxplot
p6 <- twoway_data %>%
  ggplot(aes(x = density_level, y = scheduling_latency_clean, fill = role)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = colors[c(1,3)]) +
  coord_cartesian(ylim = c(0, quantile(twoway_data$scheduling_latency_clean, 0.95))) +
  labs(
    title = "Scheduling Latency by Node Role and Density",
    subtitle = "Distribution comparison for two-way ANOVA",
    x = "Deployment Density",
    y = "Scheduling Latency (seconds)",
    fill = "Node Role"
  ) +
  theme_minimal()

ggsave(here("outputs", "figures", "06_twoway_grouped.png"), 
       p6, width = 8, height = 5)

cat("\n")
cat("======================================\n")
cat("All 6 visualizations created successfully!\n")
cat("Density levels now in logical order: Low -> Medium -> High -> Unlimited\n")
cat("Check the outputs/figures/ folder\n")
cat("======================================\n")

# Print summary for proposal
cat("\nSummary for Proposal:\n")
cat("--------------------\n")
cat("Regression: Analyzing", sum(!is.na(analysis_data$scheduling_latency_clean)), 
    "instances\n")
cat("One-Way ANOVA: Comparing", length(top_apps), "applications with", 
    nrow(anova_data), "observations\n")
cat("Two-Way ANOVA: Testing", length(unique(twoway_data$role)), "node types ×", 
    length(unique(twoway_data$density_level)), "density levels\n")

# Create summary tables while we're at it
cat("\n======================================\n")
cat("Creating summary tables...\n")

# Table 1: Dataset Overview
dataset_overview <- data.frame(
  Metric = c("Total Instances", "CN Nodes", "HN Nodes", "Unique Apps"),
  Count = c(nrow(analysis_data),
            sum(analysis_data$role == "CN"),
            sum(analysis_data$role == "HN"),
            length(unique(analysis_data$app_name)))
)

# Table 2: Analysis Sample Sizes
analysis_samples <- data.frame(
  Analysis = c("Multiple Regression", "One-Way ANOVA", "Two-Way ANOVA"),
  Sample_Size = c(
    sum(!is.na(analysis_data$scheduling_latency_clean)),
    nrow(anova_data),
    nrow(twoway_data)
  ),
  Details = c(
    "Non-missing scheduling latency",
    paste("Top 4 apps:", paste(top_apps, collapse = ", ")),
    "2 roles × 4 density levels"
  )
)

# Create tables directory
dir.create(here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)

# Save tables
write.csv(dataset_overview, here("outputs", "tables", "dataset_overview.csv"), row.names = FALSE)
write.csv(analysis_samples, here("outputs", "tables", "analysis_samples.csv"), row.names = FALSE)

cat("Summary tables saved to outputs/tables/\n")
cat("======================================\n")