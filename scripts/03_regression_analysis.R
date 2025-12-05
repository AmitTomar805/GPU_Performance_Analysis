# INFO 6105 Final Project - Multiple Linear Regression Analysis
# Research Question: Which resource requests predict scheduling latency?

# Load prepared data
load(here("data", "processed", "analysis_ready.RData"))

# Create output directories
dir.create(here("outputs", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)

# ============================================================
# EXPLORATORY ANALYSIS
# ============================================================

# Correlation matrix
cor_vars <- mlr_data %>% 
  select(log_latency, cpu_request, memory_request, disk_request, rdma_request)
cor_matrix <- cor(cor_vars)

# Save correlation plot
png(here("outputs", "figures", "reg_01_correlation_matrix.png"), 
    width = 800, height = 800)
corrplot(cor_matrix, method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black",
         title = "Correlation Matrix: Predictors and Response",
         mar = c(0, 0, 2, 0))
dev.off()

cat("Correlation Matrix:\n")
print(round(cor_matrix, 3))

# Scatterplots of predictors vs response
p1 <- ggplot(mlr_data, aes(x = cpu_request, y = log_latency)) +
  geom_point(alpha = 0.1, color = project_colors[1]) +
  geom_smooth(method = "lm", color = project_colors[2]) +
  labs(x = "CPU Cores", y = "Log(Latency + 1)")

p2 <- ggplot(mlr_data, aes(x = memory_request, y = log_latency)) +
  geom_point(alpha = 0.1, color = project_colors[1]) +
  geom_smooth(method = "lm", color = project_colors[2]) +
  labs(x = "Memory (GB)", y = "Log(Latency + 1)")

p3 <- ggplot(mlr_data, aes(x = disk_request, y = log_latency)) +
  geom_point(alpha = 0.1, color = project_colors[1]) +
  geom_smooth(method = "lm", color = project_colors[2]) +
  labs(x = "Disk (GB)", y = "Log(Latency + 1)")

p4 <- ggplot(mlr_data, aes(x = rdma_request, y = log_latency)) +
  geom_point(alpha = 0.1, color = project_colors[1]) +
  geom_smooth(method = "lm", color = project_colors[2]) +
  labs(x = "RDMA (%)", y = "Log(Latency + 1)")

scatter_plot <- (p1 + p2) / (p3 + p4) +
  plot_annotation(title = "Resource Requests vs Log Scheduling Latency")

ggsave(here("outputs", "figures", "reg_02_scatterplots.png"), 
       scatter_plot, width = 10, height = 8)

# ============================================================
# MODEL FITTING
# ============================================================

# Fit multiple linear regression model
model <- lm(log_latency ~ cpu_request + memory_request + disk_request + rdma_request,
            data = mlr_data)

cat("\n============================================================\n")
cat("REGRESSION RESULTS\n")
cat("============================================================\n\n")

# Model summary
summary(model)

# Coefficients with confidence intervals
cat("\nCoefficients with 95% CI:\n")
coef_table <- cbind(
  Estimate = coef(model),
  confint(model),
  `Std. Error` = summary(model)$coefficients[, 2],
  `t value` = summary(model)$coefficients[, 3],
  `p value` = summary(model)$coefficients[, 4]
)
print(round(coef_table, 6))

# Model fit statistics
cat("\nModel Fit:\n")
cat("R-squared:", round(summary(model)$r.squared, 4), "\n")
cat("Adjusted R-squared:", round(summary(model)$adj.r.squared, 4), "\n")
cat("F-statistic:", round(summary(model)$fstatistic[1], 2), 
    "on", summary(model)$fstatistic[2], "and", summary(model)$fstatistic[3], "DF\n")

# ============================================================
# MULTICOLLINEARITY CHECK
# ============================================================

cat("\nVariance Inflation Factors (VIF):\n")
vif_values <- vif(model)
print(round(vif_values, 2))
cat("(VIF > 5 indicates potential multicollinearity concern)\n")

# ============================================================
# DIAGNOSTIC PLOTS
# ============================================================

# Create diagnostic plots
png(here("outputs", "figures", "reg_03_diagnostics.png"), 
    width = 1000, height = 800)
par(mfrow = c(2, 2))
plot(model)
dev.off()

# Individual diagnostic plots for report
# 1. Residuals vs Fitted
png(here("outputs", "figures", "reg_04_residuals_vs_fitted.png"), 
    width = 700, height = 500)
plot(model, which = 1, main = "Residuals vs Fitted Values")
dev.off()

# 2. Q-Q Plot
png(here("outputs", "figures", "reg_05_qq_plot.png"), 
    width = 700, height = 500)
plot(model, which = 2, main = "Normal Q-Q Plot")
dev.off()

# 3. Scale-Location
png(here("outputs", "figures", "reg_06_scale_location.png"), 
    width = 700, height = 500)
plot(model, which = 3, main = "Scale-Location Plot")
dev.off()

# ============================================================
# ASSUMPTION SUMMARY
# ============================================================

cat("\n============================================================\n")
cat("LINE ASSUMPTIONS CHECK\n")
cat("============================================================\n")
cat("\nL - Linearity: Check Residuals vs Fitted plot for patterns\n")
cat("I - Independence: Assumed (cross-sectional data)\n")
cat("N - Normality: Check Q-Q plot for deviations\n")
cat("E - Equal Variance: Check Scale-Location plot for patterns\n")

# Save model for later use
save(model, cor_matrix, file = here("outputs", "regression_model.RData"))

cat("\n✓ Regression analysis complete\n")
cat("✓ Figures saved to outputs/figures/\n")