# Computational Statistics Project
# UK STATS19 - Road Accident Analysis 2025
# Data Sourcing, Cleaning and Plausibility

# 1. Load required packages
library(dplyr)
library(data.table)
library(here)
library(readxl)

# 2. Inspect column names of raw datasets

collision_columns <- names(
  fread(here("data", "raw", "collisions.csv"), nrows = 0)
)

vehicle_columns <- names(
  fread(here("data", "raw", "vehicles.csv"), nrows = 0)
)

casualty_columns <- names(
  fread(here("data", "raw", "casualties.csv"), nrows = 0)
)

print(collision_columns)
print(vehicle_columns)
print(casualty_columns)

# 3. Inspect official data guide
print(excel_sheets(here("data", "raw", "data_guide.xlsx")))

# 4. Import collision data

collisions <- fread(
  here("data", "raw", "collisions.csv"),
  select = c(
    "collision_index",
    "collision_year",
    "collision_severity",
    "number_of_vehicles",
    "number_of_casualties",
    "date",
    "time",
    "day_of_week",
    "road_type",
    "speed_limit",
    "light_conditions",
    "weather_conditions",
    "road_surface_conditions",
    "urban_or_rural_area"
  )
)

collisions <- collisions[collision_year == 2025]

print(dim(collisions))

# 5. Import vehicle data

vehicles <- fread(
  here("data", "raw", "vehicles.csv"),
  select = c(
    "collision_index",
    "collision_year",
    "vehicle_reference",
    "vehicle_type",
    "age_of_driver",
    "sex_of_driver",
    "age_of_vehicle"
  )
)

vehicles <- vehicles[collision_year == 2025]

print(dim(vehicles))

# 6. Import casualty data

casualties <- fread(
  here("data", "raw", "casualties.csv"),
  select = c(
    "collision_index",
    "collision_year",
    "casualty_reference",
    "casualty_class",
    "age_of_casualty",
    "sex_of_casualty",
    "casualty_type"
  )
)

casualties <- casualties[collision_year == 2025]

print(dim(casualties))

# 7. Check imported datasets

print(dim(collisions))
print(dim(vehicles))
print(dim(casualties))

# 8. Check collision identifiers

print(sum(is.na(collisions$collision_index)))

print(sum(duplicated(collisions$collision_index)))

print(sum(!vehicles$collision_index %in%
            collisions$collision_index))

print(sum(!casualties$collision_index %in%
            collisions$collision_index))

# 9. Aggregate vehicle data

vehicles_agg <- vehicles %>%
  group_by(collision_index) %>%
  summarise(
    vehicle_count = n(),
    .groups = "drop"
  )

print(dim(vehicles_agg))
print(head(vehicles_agg))

# 10. Aggregate casualty data

casualties_agg <- casualties %>%
  group_by(collision_index) %>%
  summarise(
    casualty_count = n(),
    .groups = "drop"
  )

print(dim(casualties_agg))
print(head(casualties_agg))

# 11. Merge datasets

accidents <- collisions %>%
  left_join(vehicles_agg, by = "collision_index") %>%
  left_join(casualties_agg, by = "collision_index")

print(dim(accidents))
print(head(accidents))

# 12. Validate merged dataset

print(sum(duplicated(accidents$collision_index)))

print(sum(is.na(accidents$vehicle_count)))

print(sum(is.na(accidents$casualty_count)))

print(sum(accidents$number_of_vehicles !=
            accidents$vehicle_count, na.rm = TRUE))

print(sum(accidents$number_of_casualties !=
            accidents$casualty_count, na.rm = TRUE))


# 13. Inspect official code list

data_guide <- read_excel(
  here("data", "raw", "data_guide.xlsx"),
  sheet = "2024_code_list"
)

print(names(data_guide))
print(head(data_guide, 15))

# 14. Extract relevant variable definitions

relevant_codes <- data_guide %>%
  filter(`field name` %in% c(
    "collision_severity",
    "speed_limit",
    "weather_conditions",
    "light_conditions",
    "road_surface_conditions",
    "road_type",
    "urban_or_rural_area",
    "day_of_week"
  ))

print(relevant_codes, n = Inf, width = Inf)

# 15. Inspect missing values before cleaning

print(colSums(is.na(accidents)))

print(round(colMeans(is.na(accidents)) * 100, 2))

# 16. Inspect official category codes

print(
  relevant_codes %>%
    select(`field name`, `code/format`, label),
  n = Inf,
  width = Inf
)

# 17. Recode missing and unknown values

accidents_clean <- accidents %>%
  mutate(
    road_type = replace(
      road_type, road_type %in% c(-1, 9), NA
    ),
    speed_limit = replace(
      speed_limit, speed_limit %in% c(-1, 99), NA
    ),
    light_conditions = replace(
      light_conditions, light_conditions == -1, NA
    ),
    weather_conditions = replace(
      weather_conditions,
      weather_conditions %in% c(-1, 9), NA
    ),
    road_surface_conditions = replace(
      road_surface_conditions,
      road_surface_conditions %in% c(-1, 9), NA
    ),
    urban_or_rural_area = replace(
      urban_or_rural_area,
      urban_or_rural_area %in% c(-1, 3), NA
    )
  )

# 18. Check missing values after recoding

print(colSums(is.na(accidents_clean)))

print(round(
  colMeans(is.na(accidents_clean)) * 100, 2
))

print(sum(!complete.cases(accidents_clean)))

print(dim(accidents_clean))

# 19. Convert categorical variables to factors

accidents_clean <- accidents_clean %>%
  mutate(
    weather_conditions = factor(
      weather_conditions,
      levels = 1:8,
      labels = c(
        "Fine",
        "Rain",
        "Snow",
        "Fine with high winds",
        "Rain with high winds",
        "Snow with high winds",
        "Fog or mist",
        "Other"
      )
    ),
    
    light_conditions = factor(
      light_conditions,
      levels = c(1, 4, 5, 6, 7),
      labels = c(
        "Daylight",
        "Darkness - lights lit",
        "Darkness - lights unlit",
        "Darkness - no lighting",
        "Darkness - lighting unknown"
      )
    ),
    
    road_surface_conditions = factor(
      road_surface_conditions,
      levels = 1:7,
      labels = c(
        "Dry",
        "Wet or damp",
        "Snow",
        "Frost or ice",
        "Flood",
        "Oil or diesel",
        "Mud"
      )
    ),
    
    road_type = factor(
      road_type,
      levels = c(1, 2, 3, 6, 7, 12),
      labels = c(
        "Roundabout",
        "One way street",
        "Dual carriageway",
        "Single carriageway",
        "Slip road",
        "One way street/Slip road"
      )
    ),
    
    urban_or_rural_area = factor(
      urban_or_rural_area,
      levels = c(1, 2),
      labels = c("Urban", "Rural")
    ),
    
    day_of_week = factor(
      day_of_week,
      levels = 1:7,
      labels = c(
        "Sunday", "Monday", "Tuesday",
        "Wednesday", "Thursday",
        "Friday", "Saturday"
      )
    )
  )

# 20. Create binary and ordinal target variables

accidents_clean <- accidents_clean %>%
  mutate(
    severity_binary = if_else(
      collision_severity %in% c(1, 2),
      1L, 0L
    ),
    
    severity_ordinal = factor(
      collision_severity,
      levels = c(3, 2, 1),
      labels = c("Slight", "Serious", "Fatal"),
      ordered = TRUE
    )
  )

# 21. Validate factor and target variables

print(str(accidents_clean))

print(table(
  accidents_clean$severity_binary,
  useNA = "always"
))

print(table(
  accidents_clean$severity_ordinal,
  useNA = "always"
))

print(colSums(is.na(accidents_clean)))

print(dim(accidents_clean))

# 22. Convert date and time variables

accidents_clean <- accidents_clean %>%
  mutate(
    date = as.Date(date, format = "%d/%m/%Y"),
    hour = as.integer(format(
      strptime(time, format = "%H:%M"), "%H"
    ))
  )

print(head(accidents_clean$date))
print(table(accidents_clean$hour, useNA = "always"))

# 23. Create plausibility flags

accidents_clean <- accidents_clean %>%
  mutate(
    flag_speed_limit = speed_limit < 20 |
      speed_limit > 70,
    
    flag_zero_vehicles = vehicle_count == 0,
    
    flag_extreme_casualty = casualty_count > 10
  )

# 24. Inspect plausibility flags

print(table(
  accidents_clean$flag_speed_limit,
  useNA = "always"
))

print(table(
  accidents_clean$flag_zero_vehicles,
  useNA = "always"
))

print(table(
  accidents_clean$flag_extreme_casualty,
  useNA = "always"
))

print(colSums(is.na(accidents_clean)))
print(dim(accidents_clean))