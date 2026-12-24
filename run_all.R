# Computational Statistics Project
# UK STATS19 - Road Accident Analysis 2025
# Main execution script

# Create required directories
dir.create("data/processed", recursive = TRUE,
           showWarnings = FALSE)

dir.create("outputs", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# 1. Data preprocessing
source("R/01_clean_flags.R")

# Further analysis scripts will be added here

message("Pipeline completed successfully.")