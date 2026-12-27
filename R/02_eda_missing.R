
# ==========================================
# Role 2 - EDA, Missingness & Ethics
# Group 6 - UK STATS19 2025
# ==========================================

# Load packages
library(dplyr)
library(ggplot2)
library(data.table)
library(car)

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




# 95% Confidence Intervals for unknown junction details

junction_ci <- accidents %>%
  group_by(collision_severity) %>%
  summarise(
    n = n(),
    unknown = sum(junction_detail %in% c(-1, 99)),
    proportion = unknown / n,
    se = sqrt(proportion * (1 - proportion) / n),
    lower_ci = proportion - 1.96 * se,
    upper_ci = proportion + 1.96 * se
  )

print(junction_ci)




# 95% Wilson Confidence Intervals for all special codes

special_ci <- accidents %>%
  mutate(
    special_weather = weather_conditions == 9,
    special_light = light_conditions == -1,
    special_surface = road_surface_conditions %in% c(-1, 9),
    special_road_type = road_type == 9,
    special_junction = junction_detail %in% c(-1, 99)
  ) %>%
  select(
    collision_severity,
    special_weather,
    special_light,
    special_surface,
    special_road_type,
    special_junction
  ) %>%
  tidyr::pivot_longer(
    cols = -collision_severity,
    names_to = "variable",
    values_to = "special"
  ) %>%
  group_by(collision_severity, variable) %>%
  summarise(
    n = n(),
    unknown = sum(special, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    proportion = unknown / n,
    z = 1.96,
    denominator = 1 + z^2 / n,
    center = (proportion + z^2 / (2 * n)) / denominator,
    margin = z * sqrt(
      proportion * (1 - proportion) / n +
        z^2 / (4 * n^2)
    ) / denominator,
    lower_ci = (center - margin) * 100,
    upper_ci = (center + margin) * 100,
    percentage = proportion * 100
  ) %>%
  select(
    collision_severity,
    variable,
    n,
    unknown,
    percentage,
    lower_ci,
    upper_ci
  )

print(special_ci, n = 15)





#horizontal confidence interval plot

ggplot(special_ci,
       aes(x = percentage,
           y = variable,
           color = collision_severity)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 2.5
  ) +
  geom_errorbar(
    aes(xmin = lower_ci, xmax = upper_ci),
    position = position_dodge(width = 0.6),
    width = 0.25
  ) +
  labs(
    title = "Unknown and Special Codes by Accident Severity",
    subtitle = "95% Wilson Confidence Intervals",
    x = "Percentage (%)",
    y = "Variable",
    color = "Accident severity"
  ) +
  theme_minimal(base_size = 12)

# Save visualization
ggsave(
  "figures/special_codes_confidence_intervals.png",
  width = 10,
  height = 6,
  dpi = 300
)




# Cramer's V: Speed Limit and Accident Severity

# Create contingency table
speed_severity_table <- table(
  accidents$speed_limit,
  accidents$collision_severity
)

print(speed_severity_table)




# Chi-square test
chi_result <- chisq.test(
  speed_severity_table,
  correct = FALSE
)

print(chi_result)

# Calculate Cramer's V
n <- sum(speed_severity_table)

cramers_v <- sqrt(
  as.numeric(chi_result$statistic) /
    (n * min(nrow(speed_severity_table) - 1,
             ncol(speed_severity_table) - 1))
)

cat("Cramer's V:", cramers_v, "\n")




# Check expected cell counts
chi_result$expected

# Check minimum expected frequency
min(chi_result$expected)




# Cramer's V for all categorical variables

variables <- c(
  "speed_limit",
  "weather_conditions",
  "light_conditions",
  "road_surface_conditions",
  "road_type"
)

cramers_results <- data.frame()

for (var in variables) {
  
  tab <- table(
    accidents[[var]],
    accidents$collision_severity
  )
  
  test <- chisq.test(tab, correct = FALSE)
  
  n <- sum(tab)
  
  v <- sqrt(
    as.numeric(test$statistic) /
      (n * min(nrow(tab) - 1, ncol(tab) - 1))
  )
  
  cramers_results <- rbind(
    cramers_results,
    data.frame(
      variable = var,
      chi_square = as.numeric(test$statistic),
      p_value = test$p.value,
      cramers_v = v,
      min_expected = min(test$expected)
    )
  )
}

print(cramers_results)





# Check Chi-square assumptions for all variables

for (var in variables) {
  
  tab <- table(
    accidents[[var]],
    accidents$collision_severity
  )
  
  test <- chisq.test(tab, correct = FALSE)
  
  cat("\nVariable:", var, "\n")
  cat("Cells with expected count below 5:",
      sum(test$expected < 5), "of", length(test$expected), "\n")
  cat("Percentage below 5:",
      round(mean(test$expected < 5) * 100, 2), "%\n")
  cat("Minimum expected count:",
      round(min(test$expected), 2), "\n")
}





# Monte Carlo Chi-square tests

set.seed(123)

for (var in variables) {
  
  tab <- table(
    accidents[[var]],
    accidents$collision_severity
  )
  
  test_mc <- chisq.test(
    tab,
    simulate.p.value = TRUE,
    B = 10000
  )
  
  cat("\nVariable:", var, "\n")
  cat("Monte Carlo p-value:", test_mc$p.value, "\n")
}





# Exploratory GVIF analysis

gvif_model <- lm(
  as.numeric(collision_severity) ~
    factor(speed_limit) +
    factor(weather_conditions) +
    factor(light_conditions) +
    factor(road_surface_conditions) +
    factor(road_type),
  data = accidents
)

# Calculate GVIF
gvif_results <- car::vif(gvif_model)

print(gvif_results)