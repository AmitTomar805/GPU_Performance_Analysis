# STEP 4: Create analysis_data from raw_data
# You already have raw_data loaded (I can see it in ls())

library(tidyverse)
library(here)

# Create the analysis variables from your existing raw_data
analysis_data <- raw_data %>%
  mutate(
    # Calculate scheduling latency (wait time)
    scheduling_latency = ifelse(!is.na(scheduled_time) & !is.na(creation_time),
                                scheduled_time - creation_time, NA),
    
    # Calculate lifespan (execution time)
    lifespan = ifelse(!is.na(deletion_time) & !is.na(scheduled_time),
                      deletion_time - scheduled_time, NA),
    
    # Keep in seconds for now
    scheduling_latency_clean = scheduling_latency,
    lifespan_clean = lifespan,
    sched_unit = "seconds",
    life_unit = "seconds",
    
    # Create density categories
    density_level = case_when(
      max_instance_per_node == -1 ~ "Unlimited",
      max_instance_per_node <= 4 ~ "Low",
      max_instance_per_node <= 8 ~ "Medium",
      TRUE ~ "High"
    )
  ) %>%
  # Remove negative values
  filter(
    is.na(scheduling_latency) | scheduling_latency >= 0,
    is.na(lifespan) | lifespan >= 0
  )

# Save the analysis data
dir.create(here("data", "processed"), recursive = TRUE, showWarnings = FALSE)
write.csv(analysis_data, 
          here("data", "processed", "analysis_data.csv"),
          row.names = FALSE)

cat("Analysis data created successfully!\n")
cat("Rows:", nrow(analysis_data), "\n")
cat("File saved to: data/processed/analysis_data.csv\n")

# Create the other objects needed for visualization
top_apps <- names(sort(table(analysis_data$app_name), decreasing = TRUE)[1:4])
cat("\nTop 4 apps:", paste(top_apps, collapse = ", "), "\n")

anova_data <- analysis_data %>%
  filter(app_name %in% top_apps, !is.na(lifespan_clean))
cat("ANOVA data rows:", nrow(anova_data), "\n")

twoway_data <- analysis_data %>%
  filter(!is.na(scheduling_latency_clean), !is.na(density_level))
cat("Two-way ANOVA data rows:", nrow(twoway_data), "\n")