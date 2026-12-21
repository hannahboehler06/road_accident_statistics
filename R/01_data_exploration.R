# Computational Statistics Project
# UK STATS19 - Road Accident Analysis 2025

# Load required packages
library(dplyr)
library(ggplot2)
library(data.table)

# Import dataset
accidents <- fread("data/collisions_2025.csv")

# Inspect dataset
dim(accidents)
names(accidents)
head(accidents)
str(accidents)

# Identify relevant variables
grep("severity", names(accidents), value = TRUE)

table(accidents$speed_limit, useNA = "always")
table(accidents$weather_conditions, useNA = "always")
table(accidents$light_conditions, useNA = "always")
table(accidents$road_surface_conditions, useNA = "always")

# Check dataset size and available years
dim(accidents)

grep("year", names(accidents), value = TRUE)

grep("severity", names(accidents), value = TRUE)

# Check available years
table(accidents$collision_year)

# Select collisions from 2025
accidents_2025 <- accidents %>%
  filter(collision_year == 2025)

dim(accidents_2025)

accidents_selected <- accidents_2025 %>%
  select(
    collision_severity,
    speed_limit,
    weather_conditions,
    light_conditions,
    road_surface_conditions
  )

dim(accidents_selected)

lapply(accidents_selected, table, useNA = "always")
