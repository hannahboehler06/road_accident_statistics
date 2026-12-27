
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

