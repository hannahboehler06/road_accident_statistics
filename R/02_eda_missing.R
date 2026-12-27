
# ==========================================
# Role 2 - EDA, Missingness & Ethics
# Group 6 - UK STATS19 2025
# ==========================================

# Load packages
library(dplyr)
library(ggplot2)
library(data.table)

# Load collision dataset
accidents <- fread("data/collisions_2025.csv")

# Check missing values
missing_summary <- accidents %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  )

# Display missing values
print(missing_summary)


# ==========================================
# Check special missing-value codes
# ==========================================

# Check important categorical variables

table(accidents$weather_conditions, useNA = "always")

table(accidents$light_conditions, useNA = "always")

table(accidents$road_surface_conditions, useNA = "always")

table(accidents$road_type, useNA = "always")

table(accidents$junction_detail, useNA = "always")




# ==========================================
# Missing / unknown value percentages
# ==========================================

unknown_summary <- data.frame(
  variable = c(
    "Weather",
    "Light",
    "Road surface",
    "Road type",
    "Junction detail"
  ),
  unknown = c(
    sum(accidents$weather_conditions == 9, na.rm = TRUE),
    sum(accidents$light_conditions == -1, na.rm = TRUE),
    sum(accidents$road_surface_conditions %in% c(-1, 9), na.rm = TRUE),
    sum(accidents$road_type == 9, na.rm = TRUE),
    sum(accidents$junction_detail %in% c(-1, 99), na.rm = TRUE)
  )
)

unknown_summary$percentage <-
  unknown_summary$unknown / nrow(accidents) * 100



# Create graph

ggplot(unknown_summary,
       aes(x = reorder(variable, percentage),
           y = percentage)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Unknown / Special Values in STATS19",
    x = "Variable",
    y = "Percentage of collisions (%)"
  ) +
  theme_minimal()

# Save graph
ggsave(
  "figures/missingness.png",
  width = 8,
  height = 5,
  dpi = 300
)



library(naniar)

# Summary of missing values
missing_summary <- miss_var_summary(accidents)

print(missing_summary)

# Visualise missing values
gg_miss_var(accidents) +
  labs(
    title = "Missing Values by Variable",
    x = "Variables",
    y = "Number of Missing Values"
  ) +
  theme_minimal()




# Overall missingness
total_missing <- sum(is.na(accidents))
total_cells <- nrow(accidents) * ncol(accidents)
missing_percentage <- total_missing / total_cells * 100

cat("Total missing values:", total_missing, "\n")
cat("Percentage of missing values:", missing_percentage, "%\n")

# Check weather condition codes
table(accidents$weather_conditions)

# Check light condition codes
table(accidents$light_conditions)




# Investigate special codes
table(accidents$road_surface_conditions)
table(accidents$road_type)
table(accidents$junction_detail)




# Count special codes
special_codes <- data.frame(
  variable = c(
    "weather_conditions",
    "light_conditions",
    "road_surface_conditions",
    "road_type",
    "junction_detail"
  ),
  special_count = c(
    sum(accidents$weather_conditions == 9),
    sum(accidents$light_conditions == -1),
    sum(accidents$road_surface_conditions %in% c(-1, 9)),
    sum(accidents$road_type == 9),
    sum(accidents$junction_detail %in% c(-1, 99))
  )
)

print(special_codes)




# Special codes by accident severity

accidents %>%
  mutate(
    special_weather = weather_conditions == 9,
    special_light = light_conditions == -1,
    special_surface = road_surface_conditions %in% c(-1, 9),
    special_road_type = road_type == 9,
    special_junction = junction_detail %in% c(-1, 99)
  ) %>%
  group_by(collision_severity) %>%
  summarise(
    across(
      c(special_weather, special_light, special_surface,
        special_road_type, special_junction),
      ~ sum(.x, na.rm = TRUE)
    ),
    n = n()
  )




# Percentage of special codes by accident severity

special_percentages <- accidents %>%
  mutate(
    special_weather = weather_conditions == 9,
    special_light = light_conditions == -1,
    special_surface = road_surface_conditions %in% c(-1, 9),
    special_road_type = road_type == 9,
    special_junction = junction_detail %in% c(-1, 99)
  ) %>%
  group_by(collision_severity) %>%
  summarise(
    across(
      c(special_weather, special_light, special_surface,
        special_road_type, special_junction),
      ~ mean(.x, na.rm = TRUE) * 100
    ),
    .groups = "drop"
  )

print(special_percentages)



#visualization

special_percentages_long <- special_percentages %>%
  tidyr::pivot_longer(
    cols = starts_with("special_"),
    names_to = "variable",
    values_to = "percentage"
  ) %>%
  mutate(
    variable = recode(
      variable,
      special_weather = "Weather",
      special_light = "Light",
      special_surface = "Road surface",
      special_road_type = "Road type",
      special_junction = "Junction detail"
    ),
    collision_severity = factor(
      collision_severity,
      levels = c(1, 2, 3),
      labels = c("Fatal", "Serious", "Slight")
    )
  )

ggplot(special_percentages_long,
       aes(x = collision_severity,
           y = percentage,
           fill = variable)) +
  geom_col(position = position_dodge(width = 0.8)) +
  labs(
    title = "Unknown and Special Codes by Accident Severity",
    x = "Accident severity",
    y = "Percentage (%)",
    fill = "Variable"
  ) +
  theme_minimal(base_size = 12)