
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 04_exploratory_analysis.R
# PURPOSE: Explore air quality patterns across monitoring stations

library(tidyverse)
library(lubridate)

# 1. Load cleaned data
air_quality <- read_csv(
  "data/processed/air_quality_cleaned.csv",
  show_col_types = FALSE
)

# 2. Ensure datetime is correctly formatted
air_quality <- air_quality |>
  mutate(datetime = as.POSIXct(datetime))

# 3. Summary statistics
summary_stats <- air_quality |>
  summarise(
    across(
      c(pm2_5, pm10, so2, no2, co, o3,
        dewp, temp, pres, wspm, rain),
      list(
        Mean = ~ mean(.x, na.rm = TRUE),
        Median = ~ median(.x, na.rm = TRUE),
        SD = ~ sd(.x, na.rm = TRUE),
        Min = ~ min(.x, na.rm = TRUE),
        Max = ~ max(.x, na.rm = TRUE)
      )
    )
  )

print(summary_stats)

write_csv(
  summary_stats,
  "outputs/tables/descriptive_statistics.csv"
)

# 4. Average PM2.5 by station
station_summary <- air_quality |>
  group_by(station) |>
  summarise(
    Mean_PM25 = mean(pm2_5, na.rm = TRUE),
    Median_PM25 = median(pm2_5, na.rm = TRUE),
    Maximum_PM25 = max(pm2_5, na.rm = TRUE),
    Observations = sum(!is.na(pm2_5)),
    .groups = "drop"
  ) |>
  arrange(desc(Mean_PM25))

print(station_summary)

write_csv(
  station_summary,
  "outputs/tables/station_summary.csv"
)

# 5. Monthly average PM2.5
monthly_summary <- air_quality |>
  mutate(month_date = floor_date(datetime, "month")) |>
  group_by(month_date) |>
  summarise(
    Mean_PM25 = mean(pm2_5, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  monthly_summary,
  "outputs/tables/monthly_summary.csv"
)

# 6. Correlation analysis
correlation_data <- air_quality |>
  select(
    pm2_5, pm10, so2, no2, co, o3,
    dewp, temp, pres, wspm, rain
  )

correlation_matrix <- cor(
  correlation_data,
  use = "pairwise.complete.obs"
)

print(round(correlation_matrix, 3))

write.csv(
  correlation_matrix,
  "outputs/tables/correlation_matrix.csv"
)

cat("\nEXPLORATORY ANALYSIS COMPLETED\n")

