
# SCRIPT: 03_data_cleaning.R
# PURPOSE: Clean and prepare air quality observations

library(tidyverse)
library(here)

air_quality <- read_csv(
  here("data", "processed", "air_quality_combined.csv"),
  show_col_types = FALSE
)

# 1. Record initial dimensions
original_rows <- nrow(air_quality)
missing_before <- sum(is.na(air_quality))

# 2. Remove duplicated station-time observations
cleaned_data <- air_quality |>
  arrange(station, datetime) |>
  distinct(station, datetime, .keep_all = TRUE)

# 3. Convert measurement columns to numeric
measurement_columns <- c(
  "pm2_5", "pm10", "so2", "no2",
  "co", "o3", "temp", "pres",
  "dew_p", "rain", "wspm"
)

measurement_columns <- intersect(
  measurement_columns,
  names(cleaned_data)
)

cleaned_data <- cleaned_data |>
  mutate(
    across(
      all_of(measurement_columns),
      as.numeric
    )
  )

# 4. Identify impossible negative measurements
# Negative pollutant concentrations and wind speed
# are treated as invalid, not automatically imputed.

nonnegative_columns <- intersect(
  c("pm2_5", "pm10", "so2", "no2",
    "co", "o3", "wspm", "rain"),
  names(cleaned_data)
)

cleaned_data <- cleaned_data |>
  mutate(
    across(
      all_of(nonnegative_columns),
      ~ ifelse(.x < 0, NA_real_, .x)
    )
  )

# 5. Save cleaned dataset
write_csv(
  cleaned_data,
  here("data", "processed", "air_quality_cleaned.csv")
)

# 6. Create cleaning summary
cleaning_summary <- tibble(
  Metric = c(
    "Original rows",
    "Final rows",
    "Rows removed",
    "Missing values before",
    "Missing values after"
  ),
  Value = c(
    original_rows,
    nrow(cleaned_data),
    original_rows - nrow(cleaned_data),
    missing_before,
    sum(is.na(cleaned_data))
  )
)

print(cleaning_summary)

write_csv(
  cleaning_summary,
  here("outputs", "tables", "cleaning_summary.csv")
)

cat("DATA CLEANING COMPLETED\n")
