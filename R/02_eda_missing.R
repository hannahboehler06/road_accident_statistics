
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




# ==========================================
# Count unknown and no-data codes separately
# ==========================================

code_quality <- data.frame(
  variable = c(
    "Weather",
    "Light conditions",
    "Road surface",
    "Road type",
    "Junction detail"
  ),
  
  unknown = c(
    sum(accidents$weather_conditions == 9, na.rm = TRUE),
    0,
    sum(accidents$road_surface_conditions == 9, na.rm = TRUE),
    sum(accidents$road_type == 9, na.rm = TRUE),
    sum(accidents$junction_detail == 99, na.rm = TRUE)
  ),
  
  no_data = c(
    0,
    sum(accidents$light_conditions == -1, na.rm = TRUE),
    sum(accidents$road_surface_conditions == -1, na.rm = TRUE),
    0,
    sum(accidents$junction_detail == -1, na.rm = TRUE)
  )
)

code_quality$unknown_percentage <-
  code_quality$unknown / nrow(accidents) * 100

code_quality$no_data_percentage <-
  code_quality$no_data / nrow(accidents) * 100

print(code_quality)





# ==========================================
# Unknown and No-Data Codes by Severity
# ==========================================

severity_quality <- accidents %>%
  mutate(
    unknown_weather = weather_conditions == 9,
    unknown_surface = road_surface_conditions == 9,
    unknown_road_type = road_type == 9,
    unknown_junction = junction_detail == 99,
    
    no_data_light = light_conditions == -1,
    no_data_surface = road_surface_conditions == -1,
    no_data_junction = junction_detail == -1
  ) %>%
  group_by(collision_severity) %>%
  summarise(
    across(
      starts_with("unknown_"),
      ~ sum(.x, na.rm = TRUE)
    ),
    across(
      starts_with("no_data_"),
      ~ sum(.x, na.rm = TRUE)
    ),
    n = n(),
    .groups = "drop"
  )

print(severity_quality)





# ==========================================
# Visualisation by Accident Severity
# ==========================================

severity_quality_long <- severity_quality %>%
  tidyr::pivot_longer(
    cols = -c(collision_severity, n),
    names_to = "variable",
    values_to = "count"
  ) %>%
  mutate(
    percentage = count / n * 100,
    type = ifelse(
      grepl("^unknown_", variable),
      "Unknown",
      "No data"
    ),
    variable = gsub("^(unknown_|no_data_)", "", variable),
    variable = gsub("_", " ", variable),
    collision_severity = factor(
      collision_severity,
      levels = c(1, 2, 3),
      labels = c("Fatal", "Serious", "Slight")
    )
  )

severity_quality_plot <- ggplot(
  severity_quality_long,
  aes(x = percentage, y = variable, fill = type)
) +
  geom_col(position = "dodge") +
  facet_wrap(~ collision_severity, ncol = 1) +
  labs(
    title = "Data Quality by Severity",
    x = "Percentage within severity group (%)",
    y = NULL,
    fill = "Code type"
  ) +
  theme_minimal(base_size = 12)

print(severity_quality_plot)

ggsave(
  filename = "figures/data_quality_by_severity.png",
  plot = severity_quality_plot,
  width = 10,
  height = 9,
  dpi = 300
)






# Visualise unknown and no-data percentages

code_quality_long <- code_quality %>%
  tidyr::pivot_longer(
    cols = c(unknown_percentage, no_data_percentage),
    names_to = "type",
    values_to = "percentage"
  ) %>%
  mutate(
    type = dplyr::recode(
      type,
      unknown_percentage = "Unknown",
      no_data_percentage = "No data"
    )
  )

code_quality_plot <- ggplot(
  code_quality_long,
  aes(x = variable, y = percentage, fill = type)
) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Data Quality: Unknown vs. No Data",
    x = NULL,
    y = "Percentage of collisions (%)",
    fill = "Code type"
  ) +
  theme_minimal(base_size = 12)

print(code_quality_plot)

ggsave(
  "figures/code_quality.png",
  plot = code_quality_plot,
  width = 11,
  height = 6,
  dpi = 300
)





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
    variable = dplyr::recode(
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




# ==========================================
# 95% Wilson Confidence Intervals
# for Unknown and No-Data Codes
# ==========================================

severity_quality_ci <- severity_quality_long %>%
  group_by(collision_severity, variable, type) %>%
  mutate(
    proportion = count / n,
    z = 1.96,
    denominator = 1 + z^2 / n,
    
    center = (proportion + z^2 / (2 * n)) / denominator,
    
    margin = z * sqrt(
      proportion * (1 - proportion) / n +
        z^2 / (4 * n^2)
    ) / denominator,
    
    lower_ci = (center - margin) * 100,
    lower_ci = pmax(0, lower_ci),
    upper_ci = (center + margin) * 100,
    
    percentage = proportion * 100
  ) %>%
  ungroup()

print(severity_quality_ci)




# ==========================================
# Plot: Wilson Confidence Intervals
# ==========================================

severity_ci_plot <- ggplot(
  severity_quality_ci,
  aes(
    x = percentage,
    y = variable,
    color = type
  )
) +
  geom_point(
    position = position_dodge(width = 0.5),
    size = 2
  ) +
  geom_errorbar(
    aes(xmin = lower_ci, xmax = upper_ci),
    position = position_dodge(width = 0.5),
    width = 0.2
  ) +
  facet_wrap(~ collision_severity, ncol = 1) +
  labs(
    title = "Data Quality: Wilson Intervals",
    subtitle = "95% Wilson Confidence Intervals",
    x = "Percentage (%)",
    y = NULL,
    color = "Code type"
  ) +
  theme_minimal(base_size = 12)

print(severity_ci_plot)

ggsave(
  filename = "figures/data_quality_confidence_intervals.png",
  plot = severity_ci_plot,
  width = 11,
  height = 9,
  dpi = 300
)





# The previous special_ci plot was removed because `special_ci` is not created in this script.
# The updated Wilson confidence-interval plot is created above using `severity_quality_ci`.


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





# ==========================================
# Visualisation of Cramer's V
# ==========================================

# Create Cramer's V plot

cramers_plot <- ggplot(
  cramers_results,
  aes(x = reorder(variable, cramers_v),
      y = cramers_v)
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_x_discrete(labels = c(
    speed_limit = "Speed limit",
    light_conditions = "Light conditions",
    road_type = "Road type",
    weather_conditions = "Weather conditions",
    road_surface_conditions = "Road surface"
  )) +
  labs(
    title = "Accident Severity: Associations",
    subtitle = "Measured using Cramer's V",
    x = NULL,
    y = "Cramer's V"
  ) +
  theme_minimal(base_size = 12)

# Display plot
print(cramers_plot)

# Save plot
ggsave(
  filename = "figures/cramers_v.png",
  plot = cramers_plot,
  width = 9,
  height = 5,
  dpi = 300
)






# ==========================================
# Holm correction for multiple testing
# ==========================================

cramers_results$p_holm <- p.adjust(
  cramers_results$p_value,
  method = "holm"
)

print(cramers_results)





# ==========================================
# Verify special codes
# ==========================================

cat("Light conditions:\n")
print(sort(unique(accidents$light_conditions)))

cat("Road surface conditions:\n")
print(sort(unique(accidents$road_surface_conditions)))

cat("Junction detail:\n")
print(sort(unique(accidents$junction_detail)))