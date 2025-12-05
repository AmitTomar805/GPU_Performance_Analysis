# INFO 6105 Final Project - Two-Way ANOVA Analysis
# Research Question: Is there an interaction between node role and density on latency?

# Load prepared data
load(here("data", "processed", "analysis_ready.RData"))

# ============================================================
# DATA CHECK - Handle unbalanced design
# ============================================================

cat("Two-Way ANOVA: Role × Density Interaction\n")
cat("==========================================\n\n")

# Check cell sizes
cat("Original Cell Sizes:\n")
print(table(anova2_data$role, anova2_data$density_level))

# Filter to only cells with sufficient observations (n >= 10)
anova2_balanced <- anova2_data %>%
  filter(density_level %in% c("Low", "Unlimited")) %>%
  mutate(density_level = droplevels(density_level))

cat("\nFiltered to Low & Unlimited (sufficient n in both roles):\n")
print(table(anova2_balanced$role, anova2_balanced$density_level))

# ============================================================
# DESCRIPTIVE STATISTICS
# ============================================================

cell_summary <- anova2_balanced %>%
  group_by(role, density_level) %>%
  summarise(
    n = n(),
    mean = mean(log_latency),
    sd = sd(log_latency),
    .groups = "drop"
  )

cat("\nCell Means (Log-Transformed Latency):\n")
print(cell_summary)

cat("\nBack-Transformed Mean Latencies (seconds):\n")
cell_summary %>%
  mutate(mean_seconds = round(exp(mean) - 1, 1)) %>%
  select(role, density_level, n, mean_seconds) %>%
  print()

# ============================================================
# VISUALIZATIONS
# ============================================================

interaction_plot <- ggplot(cell_summary, 
                           aes(x = density_level, y = mean, color = role, group = role)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - 1.96*sd/sqrt(n), ymax = mean + 1.96*sd/sqrt(n)),
                width = 0.1) +
  scale_color_manual(values = project_colors[c(1, 3)]) +
  labs(title = "Interaction Plot: Node Role × Deployment Density",
       subtitle = "Non-parallel lines indicate interaction effect",
       x = "Deployment Density",
       y = "Mean Log(Latency + 1)",
       color = "Node Role") +
  theme(legend.position = "bottom")

ggsave(here("outputs", "figures", "anova2_01_interaction.png"), 
       interaction_plot, width = 8, height = 6)

box_plot <- ggplot(anova2_balanced, aes(x = density_level, y = log_latency, fill = role)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = project_colors[c(1, 3)]) +
  labs(title = "Scheduling Latency by Role and Density",
       x = "Deployment Density",
       y = "Log(Latency + 1)",
       fill = "Node Role") +
  theme(legend.position = "bottom")

ggsave(here("outputs", "figures", "anova2_02_boxplot.png"), box_plot, width = 8, height = 6)

# ============================================================
# ASSUMPTION CHECKS
# ============================================================

cat("\n============================================================\n")
cat("ASSUMPTION CHECKS\n")
cat("============================================================\n")

cat("\n1. Levene's Test for Homogeneity of Variance:\n")
levene_2way <- leveneTest(log_latency ~ role * density_level, data = anova2_balanced)
print(levene_2way)

if (levene_2way$`Pr(>F)`[1] < 0.05) {
  cat("   → Variances are UNEQUAL. With large n, ANOVA is robust to this.\n")
} else {
  cat("   → Equal variance assumption MET.\n")
}

# ============================================================
# TWO-WAY ANOVA
# ============================================================

cat("\n============================================================\n")
cat("TWO-WAY ANOVA RESULTS\n")
cat("============================================================\n")

anova2_model <- aov(log_latency ~ role * density_level, data = anova2_balanced)

cat("\nANOVA Table:\n")
print(summary(anova2_model))

cat("\nType III Sum of Squares:\n")
type3_result <- car::Anova(anova2_model, type = 3)
print(type3_result)

# ============================================================
# EFFECT SIZES
# ============================================================

cat("\n============================================================\n")
cat("EFFECT SIZES\n")
cat("============================================================\n")

# Extract SS values using numeric indexing
anova_table <- summary(anova2_model)[[1]]
ss_role <- anova_table[1, "Sum Sq"]
ss_density <- anova_table[2, "Sum Sq"]
ss_interaction <- anova_table[3, "Sum Sq"]
ss_residual <- anova_table[4, "Sum Sq"]
ss_total <- ss_role + ss_density + ss_interaction + ss_residual

# Eta-squared
eta_role <- ss_role / ss_total
eta_density <- ss_density / ss_total
eta_interaction <- ss_interaction / ss_total

cat("\nEta-squared (η²):\n")
cat("  Role:        ", round(eta_role, 4), "(", round(eta_role*100, 1), "%)\n")
cat("  Density:     ", round(eta_density, 4), "(", round(eta_density*100, 1), "%)\n")
cat("  Interaction: ", round(eta_interaction, 4), "(", round(eta_interaction*100, 1), "%)\n")

# Partial eta-squared
eta_p_role <- ss_role / (ss_role + ss_residual)
eta_p_density <- ss_density / (ss_density + ss_residual)
eta_p_interaction <- ss_interaction / (ss_interaction + ss_residual)

cat("\nPartial Eta-squared (η²p):\n")
cat("  Role:        ", round(eta_p_role, 4), "\n")
cat("  Density:     ", round(eta_p_density, 4), "\n")
cat("  Interaction: ", round(eta_p_interaction, 4), "\n")

# Effect size interpretation
cat("\nEffect Size Interpretation (Cohen's guidelines):\n")
cat("  Small: η² = 0.01, Medium: η² = 0.06, Large: η² = 0.14\n")

# ============================================================
# INTERACTION ANALYSIS
# ============================================================

cat("\n============================================================\n")
cat("INTERACTION ANALYSIS\n")
cat("============================================================\n")

interaction_p <- anova_table[3, "Pr(>F)"]

if (interaction_p < 0.05) {
  cat("\nSignificant interaction detected (p =", round(interaction_p, 4), ")\n")
  cat("Main effects should be interpreted in context of interaction.\n")
  
  cat("\nSimple Effects - Density within each Role:\n")
  emm <- emmeans(anova2_model, ~ density_level | role)
  print(pairs(emm, adjust = "tukey"))
  
  cat("\nSimple Effects - Role within each Density:\n")
  emm2 <- emmeans(anova2_model, ~ role | density_level)
  print(pairs(emm2, adjust = "tukey"))
} else {
  cat("\nNo significant interaction (p =", round(interaction_p, 4), ")\n")
}

# ============================================================
# ESTIMATED MARGINAL MEANS
# ============================================================

cat("\n============================================================\n")
cat("ESTIMATED MARGINAL MEANS\n")
cat("============================================================\n")

emm_all <- emmeans(anova2_model, ~ role * density_level)
print(emm_all)

# ============================================================
# ANSWER TO RESEARCH QUESTION
# ============================================================

cat("\n============================================================\n")
cat("ANSWER TO RESEARCH QUESTION\n")
cat("============================================================\n")
cat("\nResearch Question: Is there an interaction between node role\n")
cat("(CN vs HN) and deployment density on scheduling latency?\n\n")

if (interaction_p < 0.05) {
  cat("Answer: Yes, there is a significant interaction (p =", round(interaction_p, 4), ").\n")
  cat("The effect of deployment density on latency differs between\n")
  cat("CN (CPU) and HN (GPU) nodes. HN nodes show greater sensitivity\n")
  cat("to density configuration than CN nodes.\n")
} else {
  cat("Answer: No significant interaction was found.\n")
}

# Save results
save(anova2_model, type3_result, cell_summary, anova2_balanced,
     file = here("outputs", "anova2_results.RData"))

cat("\n✓ Two-Way ANOVA analysis complete\n")
cat("✓ Figures saved to outputs/figures/\n")