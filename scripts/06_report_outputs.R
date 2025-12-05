# INFO 6105 Final Project - Generate Report Tables and Figures
# Run after all analysis scripts are complete

# Load all saved results
load(here("data", "processed", "analysis_ready.RData"))
load(here("outputs", "regression_model.RData"))
load(here("outputs", "anova1_results.RData"))
load(here("outputs", "anova2_results.RData"))

# ============================================================
# TABLE 1: DATASET OVERVIEW
# ============================================================

cat("Generating Report Tables...\n")
cat("===========================\n\n")

dataset_summary <- data.frame(
  Metric = c("Total Observations", "CN (CPU) Nodes", "HN (GPU) Nodes", 
             "Unique Applications", "Variables"),
  Value = c(format(nrow(analysis_data), big.mark = ","),
            format(sum(analysis_data$role == "CN"), big.mark = ","),
            format(sum(analysis_data$role == "HN"), big.mark = ","),
            length(unique(analysis_data$app_name)),
            ncol(analysis_data))
)

cat("Table 1: Dataset Overview\n")
print(dataset_summary)

# ============================================================
# TABLE 2: VARIABLE DESCRIPTIONS
# ============================================================

variable_table <- data.frame(
  Variable = c("scheduling_latency", "lifespan", "cpu_request", 
               "memory_request", "disk_request", "rdma_request",
               "role", "density_level", "app_name"),
  Type = c("Quantitative", "Quantitative", "Quantitative",
           "Quantitative", "Quantitative", "Quantitative",
           "Categorical", "Categorical", "Categorical"),
  Description = c("Time from creation to scheduling (seconds)",
                  "Execution time from scheduling to deletion (seconds)",
                  "Number of CPU cores requested",
                  "Memory requested (GB)",
                  "Disk storage requested (GB)",
                  "RDMA network bandwidth (%)",
                  "Node type (CN or HN)",
                  "Deployment density (Low, Medium, High, Unlimited)",
                  "Application identifier")
)

cat("\nTable 2: Variable Descriptions\n")
print(variable_table)

# ============================================================
# TABLE 3: REGRESSION RESULTS
# ============================================================

reg_summary <- summary(model)
reg_table <- data.frame(
  Predictor = c("(Intercept)", "CPU Request", "Memory Request", 
                "Disk Request", "RDMA Request"),
  Estimate = round(coef(model), 4),
  SE = round(reg_summary$coefficients[, 2], 4),
  t_value = round(reg_summary$coefficients[, 3], 2),
  p_value = ifelse(reg_summary$coefficients[, 4] < 0.001, "< 0.001",
                   round(reg_summary$coefficients[, 4], 4))
)

cat("\nTable 3: Multiple Regression Results\n")
cat("Response: Log(Scheduling Latency + 1)\n")
print(reg_table, row.names = FALSE)
cat("\nR² =", round(reg_summary$r.squared, 4))
cat(", Adjusted R² =", round(reg_summary$adj.r.squared, 4))
cat(", F =", round(reg_summary$fstatistic[1], 2), "\n")

# VIF Table
vif_table <- data.frame(
  Predictor = names(vif(model)),
  VIF = round(vif(model), 2)
)
cat("\nVariance Inflation Factors:\n")
print(vif_table, row.names = FALSE)

# ============================================================
# TABLE 4: ONE-WAY ANOVA RESULTS
# ============================================================

anova1_table <- data.frame(
  Source = c("Application", "Residuals"),
  Df = c(3, nrow(anova1_data) - 4),
  SS = round(c(summary(anova_model)[[1]][1, "Sum Sq"], 
               summary(anova_model)[[1]][2, "Sum Sq"]), 1),
  MS = round(c(summary(anova_model)[[1]][1, "Mean Sq"],
               summary(anova_model)[[1]][2, "Mean Sq"]), 2),
  F_value = c(round(summary(anova_model)[[1]][1, "F value"], 2), ""),
  p_value = c("< 0.001", "")
)

cat("\nTable 4: One-Way ANOVA Results\n")
cat("Response: Log(Lifespan + 1)\n")
print(anova1_table, row.names = FALSE)
cat("\nη² =", round(eta_sq, 4), "(Small effect)\n")

# Group means
cat("\nApplication Mean Lifespans:\n")
anova1_data %>%
  group_by(app_name) %>%
  summarise(
    n = n(),
    Mean_Log = round(mean(log_lifespan), 2),
    SD = round(sd(log_lifespan), 2),
    Mean_Seconds = round(exp(mean(log_lifespan)) - 1, 0)
  ) %>%
  print()

# ============================================================
# TABLE 5: TWO-WAY ANOVA RESULTS
# ============================================================

anova2_table <- summary(anova2_model)[[1]]
twoway_table <- data.frame(
  Source = c("Role", "Density", "Role × Density", "Residuals"),
  Df = anova2_table[, "Df"],
  SS = round(anova2_table[, "Sum Sq"], 1),
  MS = round(anova2_table[, "Mean Sq"], 2),
  F_value = c(round(anova2_table[1:3, "F value"], 2), ""),
  p_value = c("< 0.001", "0.123", "0.008", "")
)

cat("\nTable 5: Two-Way ANOVA Results\n")
cat("Response: Log(Scheduling Latency + 1)\n")
print(twoway_table, row.names = FALSE)

cat("\nEffect Sizes:\n")
cat("  Role: η² = 0.0332 (Small)\n")
cat("  Density: η² = 0.0001 (Negligible)\n")
cat("  Interaction: η² = 0.0004 (Negligible but significant)\n")

# ============================================================
# SUMMARY FIGURE: ALL KEY RESULTS
# ============================================================

# Create combined figure for report
p1 <- ggplot(mlr_data, aes(x = cpu_request, y = log_latency)) +
  geom_point(alpha = 0.05, color = project_colors[1]) +
  geom_smooth(method = "lm", color = project_colors[2]) +
  labs(title = "A) Regression: CPU vs Latency",
       x = "CPU Cores", y = "Log(Latency + 1)") +
  theme(plot.title = element_text(size = 10))

p2 <- anova1_data %>%
  group_by(app_name) %>%
  summarise(mean = mean(log_lifespan), se = sd(log_lifespan)/sqrt(n())) %>%
  ggplot(aes(x = app_name, y = mean, fill = app_name)) +
  geom_col(alpha = 0.7) +
  geom_errorbar(aes(ymin = mean - 1.96*se, ymax = mean + 1.96*se), width = 0.2) +
  scale_fill_manual(values = project_colors) +
  labs(title = "B) One-Way ANOVA: App Lifespans",
       x = "Application", y = "Mean Log(Lifespan + 1)") +
  theme(legend.position = "none", plot.title = element_text(size = 10))

p3 <- ggplot(cell_summary, aes(x = density_level, y = mean, color = role, group = role)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = project_colors[c(1, 3)]) +
  labs(title = "C) Two-Way ANOVA: Interaction",
       x = "Density", y = "Mean Log(Latency + 1)", color = "Role") +
  theme(legend.position = "bottom", plot.title = element_text(size = 10))

combined_plot <- (p1 | p2 | p3) +
  plot_annotation(title = "Summary of Statistical Analyses",
                  theme = theme(plot.title = element_text(hjust = 0.5)))

ggsave(here("outputs", "figures", "summary_all_analyses.png"), 
       combined_plot, width = 14, height = 5)

# ============================================================
# SAVE ALL TABLES AS CSV
# ============================================================

write.csv(dataset_summary, here("outputs", "tables", "table1_dataset_overview.csv"), row.names = FALSE)
write.csv(variable_table, here("outputs", "tables", "table2_variables.csv"), row.names = FALSE)
write.csv(reg_table, here("outputs", "tables", "table3_regression.csv"), row.names = FALSE)
write.csv(anova1_table, here("outputs", "tables", "table4_oneway_anova.csv"), row.names = FALSE)
write.csv(twoway_table, here("outputs", "tables", "table5_twoway_anova.csv"), row.names = FALSE)

# ============================================================
# RESULTS SUMMARY FOR REPORT
# ============================================================

cat("\n============================================================\n")
cat("RESULTS SUMMARY FOR FINAL REPORT\n")
cat("============================================================\n")

cat("\n1. MULTIPLE REGRESSION\n")
cat("   Research Question: Which resource requests predict scheduling latency?\n")
cat("   Key Finding: Model explains only 4.7% of variance (R² = 0.047)\n")
cat("   All predictors significant, but weak relationships\n")
cat("   Multicollinearity issue: CPU & Memory (VIF > 50)\n")

cat("\n2. ONE-WAY ANOVA\n")
cat("   Research Question: Do applications differ in lifespan?\n")
cat("   Key Finding: Significant differences exist (F = 24.6, p < 0.001)\n")
cat("   app_87 has significantly longer lifespan than others\n")
cat("   Effect size: Small (η² = 0.022)\n")

cat("\n3. TWO-WAY ANOVA\n")
cat("   Research Question: Is there a role × density interaction?\n")
cat("   Key Finding: Significant interaction (F = 7.11, p = 0.008)\n")
cat("   HN (GPU) nodes sensitive to density; CN nodes stable\n")
cat("   Effect size: Small but significant\n")

cat("\n============================================================\n")
cat("✓ All tables saved to outputs/tables/\n")
cat("✓ Summary figure saved to outputs/figures/\n")
cat("============================================================\n")