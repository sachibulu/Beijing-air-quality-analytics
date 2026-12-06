
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 06_feature_engineering.R
# PURPOSE: Create features for next-hour PM2.5 prediction

library(tidyverse)
library(lubridate)

# 1. Load cleaned data

air_quality <- read_csv(
  "data/processed/air_quality_cleaned.csv",
  show_col_types = FALSE
) |>
  mutate(
    datetime = as.POSIXct(datetime)
  ) |>
  arrange(station, datetime)

# 2. Create time-based features

features <- air_quality |>
  mutate(
    hour = hour(datetime),
    month = month(datetime),
    day = day(datetime),
    weekday = wday(datetime, label = TRUE),
    season = case_when(
      month %in% c(12, 1, 2) ~ "Winter",
      month %in% c(3, 4, 5) ~ "Spring",
      month %in% c(6, 7, 8) ~ "Summer",
      TRUE ~ "Autumn"
    )
  ) |>
  
  # 3. Generate historical features separately
  # for each monitoring station
  
  group_by(station) |>
  arrange(datetime, .by_group = TRUE) |>
  mutate(
    pm25_lag1 = lag(pm2_5, 1),
    pm25_lag2 = lag(pm2_5, 2),
    pm25_next_hour = lead(pm2_5, 1),
    next_datetime = lead(datetime, 1)
  ) |>
  ungroup()

# 4. Check whether the next observation is
# exactly one hour later

features <- features |>
  mutate(
    time_difference = as.numeric(
      difftime(
        next_datetime,
        datetime,
        units = "hours"
      )
    )
  ) |>
  filter(time_difference == 1)

# 5. Remove rows without the required target
# or historical PM2.5 features

features <- features |>
  filter(
    !is.na(pm25_lag1),
    !is.na(pm25_lag2),
    !is.na(pm25_next_hour)
  )

# 6. Convert categorical features into factors

features <- features |>
  mutate(
    station = as.factor(station),
    season = as.factor(season),
    weekday = as.factor(weekday),
    wd = as.factor(wd)
  )

# 7. Save engineered dataset

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  features,
  "data/processed/air_quality_features.csv"
)

# 8. Display feature dataset information

cat("FEATURE ENGINEERING COMPLETED\n")

cat(
  "Feature dataset rows:",
  nrow(features),
  "\n"
)

cat(
  "Feature dataset columns:",
  ncol(features),
  "\n"
)

cat("\nFEATURE COLUMN NAMES:\n")
print(names(features))

cat("\nSTATION DISTRIBUTION:\n")
print(count(features, station))

cat("\nMISSING VALUES:\n")
print(
  colSums(is.na(features))
)

cat("\nTARGET SUMMARY:\n")
print(
  summary(features$pm25_next_hour)
)

cat("\nFEATURE DATASET SAVED SUCCESSFULLY\n")
