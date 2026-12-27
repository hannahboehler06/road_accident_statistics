# Computational Statistics Project
# UK STATS19 - Road Accident Analysis 2025
# Main execution script

library(here)

# Create required directories
dir.create(here("data", "processed"),
           recursive = TRUE,
           showWarnings = FALSE)

dir.create(here("outputs"), showWarnings = FALSE)
dir.create(here("figures"), showWarnings = FALSE)

# 1. Data preprocessing
source(here("R", "01_clean_flags.R"))

# Further analysis scripts will be added here

message("Pipeline completed successfully.")
