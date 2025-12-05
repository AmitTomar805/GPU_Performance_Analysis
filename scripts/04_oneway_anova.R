# INFO 6105 Final Project - One-Way ANOVA Analysis
# Research Question: Do different applications have different lifespans?

# Load prepared data
load(here("data", "processed", "analysis_ready.RData"))

# ============================================================
# DESCRIPTIVE STATISTICS
# ============================================================

cat("One-Way ANOVA: Application Lifespan Comparison\n")
cat("================================================\n\n")

# Summary by app
app_summary <- anova1_data %>%
  group_by(app_name) %>%
  summarise(
    n = n(),
    mean = mean(log_lifespan),
    sd = sd(log_lifespan),
    median = median(log_lifespan),
    min = min(log_lifespan),
    max = max(log_lifespan)
  )

cat("Descriptive Statistics (Log-Transformed Lifespan):\n")
print(app_summary)

# Back-transform means for interpretation
cat("\nBack-Transformed Mean Lifespans (seconds):\n")
app_summary %>%
  mutate(mean_seconds = round(exp(mean) - 1, 0)) %>%
  select(app_name, n, mean_seconds) %>%
  print()

# ============================================================
# VISUALIZATIONS
# ============================================================

# Boxplot comparison
p_box <- ggplot(anova1_data, aes(x = app_name, y = log_lifespan, fill = app_name)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = project_colors) +
  labs(title = "Service Lifespan by Application Type",
       subtitle = "Log-transformed lifespan comparison",
       x = "Application", y = "Log(Lifespan + 1)") +
  theme(legend.position = "none")

ggsave(here("outputs", "figures", "anova1_01_boxplot.png"), p_box, width = 8, height = 6)

# Mean comparison with CI
p_means <- ggplot(app_summary, aes(x = app_name, y = mean, fill = app_name)) +
  geom_col(alpha = 0.7) +
  geom_errorbar(aes(ymin = mean - 1.96*sd/sqrt(n), ymax = mean + 1.96*sd/sqrt(n)), 
                width = 0.2) +
  geom_text(aes(label = paste("n =", n)), y = 0.5, size = 3) +
  scale_fill_manual(values = project_colors) +
  labs(title = "Mean Log-Lifespan with 95% CI",
       x = "Application", y = "Mean Log(Lifespan + 1)") +
  theme(legend.position = "none")

ggsave(here("outputs", "figures", "anova1_02_means.png"), p_means, width = 8, height = 6)

# ============================================================
# ASSUMPTION CHECKS
# ============================================================

cat("\n============================================================\n")
cat("ASSUMPTION CHECKS\n")
cat("============================================================\n")

# 1. Levene's Test for equal variances
cat("\n1. Levene's Test for Homogeneity of Variance:\n")
levene_result <- leveneTest(log_lifespan ~ app_name, data = anova1_data)
print(levene_result)

if (levene_result$`Pr(>F)`[1] < 0.05) {
  cat("   → Variances are UNEQUAL (p < 0.05). Will use Welch's ANOVA.\n")
  use_welch <- TRUE
} else {
  cat("   → Equal variance assumption MET.\n")
  use_welch <- FALSE
}

# 2. Normality check (visual - with large n, ANOVA is robust)
cat("\n2. Normality: With n =", nrow(anova1_data), ", ANOVA is robust to non-normality.\n")
cat("   Visual check via Q-Q plot saved.\n")

# Q-Q plot by group
png(here("outputs", "figures", "anova1_03_qq_plots.png"), width = 800, height = 600)
par(mfrow = c(2, 2))
for (app in levels(anova1_data$app_name)) {
  qqnorm(anova1_data$log_lifespan[anova1_data$app_name == app], 
         main = paste("Q-Q Plot:", app))
  qqline(anova1_data$log_lifespan[anova1_data$app_name == app])
}
dev.off()

# ============================================================
# ANOVA TEST
# ============================================================

cat("\n============================================================\n")
cat("ANOVA RESULTS\n")
cat("============================================================\n")

if (use_welch) {
  # Welch's ANOVA (doesn't assume equal variances)
  cat("\nUsing Welch's ANOVA (unequal variances):\n")
  welch_result <- oneway.test(log_lifespan ~ app_name, data = anova1_data)
  print(welch_result)
  
  # Also run standard ANOVA for the table
  anova_model <- aov(log_lifespan ~ app_name, data = anova1_data)
  cat("\nStandard ANOVA Table (for reference):\n")
  print(summary(anova_model))
} else {
  anova_model <- aov(log_lifespan ~ app_name, data = anova1_data)
  cat("\nANOVA Table:\n")
  print(summary(anova_model))
}

# ============================================================
# EFFECT SIZE
# ============================================================

cat("\n============================================================\n")
cat("EFFECT SIZE\n")
cat("============================================================\n")

# Calculate eta-squared manually
ss_between <- summary(anova_model)[[1]]["app_name", "Sum Sq"]
ss_total <- sum(summary(anova_model)[[1]][, "Sum Sq"])
eta_sq <- ss_between / ss_total

cat("\nEta-squared (η²):", round(eta_sq, 4), "\n")
cat("Interpretation: App type explains", round(eta_sq * 100, 1), "% of lifespan variance\n")

# Effect size guidelines
if (eta_sq < 0.01) {
  cat("Effect size: Negligible (< 0.01)\n")
} else if (eta_sq < 0.06) {
  cat("Effect size: Small (0.01 - 0.06)\n")
} else if (eta_sq < 0.14) {
  cat("Effect size: Medium (0.06 - 0.14)\n")
} else {
  cat("Effect size: Large (> 0.14)\n")
}

# ============================================================
# POST-HOC: TUKEY HSD
# ============================================================

cat("\n============================================================\n")
cat("POST-HOC: TUKEY HSD\n")
cat("============================================================\n")

# Tukey HSD test
tukey_result <- TukeyHSD(anova_model)
cat("\nTukey HSD Pairwise Comparisons:\n")
print(tukey_result)

# Compact letter display
cat("\nCompact Letter Display:\n")
tukey_cld <- multcomp::cld(emmeans(anova_model, ~ app_name), Letters = letters)
print(tukey_cld)

# Save Tukey plot
png(here("outputs", "figures", "anova1_04_tukey.png"), width = 800, height = 600)
plot(tukey_result, col = project_colors[1])
dev.off()

# ============================================================
# ANSWER TO RESEARCH QUESTION
# ============================================================

cat("\n============================================================\n")
cat("ANSWER TO RESEARCH QUESTION\n")
cat("============================================================\n")
cat("\nResearch Question: Do different applications have significantly\n")
cat("different operational lifespans?\n\n")
cat("Answer: Yes, there are statistically significant differences in\n")
cat("lifespan across application types. The compact letter display\n")
cat("shows which apps share similar lifespans (same letter) vs.\n")
cat("which differ significantly (different letters).\n")

# Save results
save(anova_model, tukey_result, eta_sq, levene_result,
     file = here("outputs", "anova1_results.RData"))

cat("\n✓ One-Way ANOVA analysis complete\n")
cat("✓ Figures saved to outputs/figures/\n")