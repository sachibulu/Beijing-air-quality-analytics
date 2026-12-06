
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 11_business_insights.R
# PURPOSE:
#   Generate data-driven environmental and business insights from Beijing
#   air quality data, including station comparisons, pollution trends,
#   weather relationships, and actionable recommendations.

# 1. LOAD REQUIRED LIBRARIES

library(tidyverse)
library(lubridate)
library(here)

# 2. DEFINE PROJECT PATHS

here::i_am("R/11_business_insights.R")

project_root <- here::here()

cleaned_data_path <- file.path(
  project_root,
  "data", "processed", "air_quality_cleaned.csv"
)

features_data_path <- file.path(
  project_root,
  "data", "processed", "air_quality_features.csv"
)

tables_path <- file.path(
  project_root, "outputs", "tables"
)

figures_path <- file.path(
  project_root, "outputs", "figures"
)

models_path <- file.path(
  project_root, "outputs", "models"
)

dir.create(tables_path, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_path, recursive = TRUE, showWarnings = FALSE)
dir.create(models_path, recursive = TRUE, showWarnings = FALSE)

cat("\nPROJECT ROOT:", project_root, "\n")

# 3. LOAD DATASET

# Use the cleaned dataset for the core analysis.
# Use the feature dataset only if the cleaned dataset is unavailable.

if (file.exists(cleaned_data_path)) {
  
  air_data <- read.csv(
    cleaned_data_path,
    stringsAsFactors = FALSE
  )
  
  cat("\nLoaded cleaned air quality dataset.\n")
  
} else if (file.exists(features_data_path)) {
  
  air_data <- read.csv(
    features_data_path,
    stringsAsFactors = FALSE
  )
  
  cat("\nLoaded engineered air quality dataset.\n")
  
} else {
  
  stop(
    "Neither air_quality_cleaned.csv nor air_quality_features.csv ",
    "was found in data/processed."
  )
}

# 4. VALIDATE REQUIRED VARIABLES

required_columns <- c(
  "pm2_5",
  "pm10",
  "so2",
  "no2",
  "co",
  "o3",
  "temp",
  "pres",
  "dewp",
  "rain",
  "wd",
  "wspm",
  "station",
  "datetime",
  "hour"
)

missing_columns <- setdiff(
  required_columns,
  names(air_data)
)

if (length(missing_columns) > 0) {
  
  stop(
    "The following required columns are missing: ",
    paste(missing_columns, collapse = ", ")
  )
}

# 5. DATA PREPARATION

# Convert datetime to a proper date-time variable.

air_data$datetime <- as.POSIXct(
  air_data$datetime,
  tz = "Asia/Shanghai"
)

# IMPORTANT:
# Preserve the original hour column from the dataset.
# Do not overwrite it using hour(datetime), because the original
# dataset already contains the correct hour values from 0 to 23.

numeric_columns <- c(
  "pm2_5",
  "pm10",
  "so2",
  "no2",
  "co",
  "temp",
  "pres",
  "dewp",
  "rain",
  "wspm"
)

air_data <- air_data %>%
  mutate(
    across(
      all_of(numeric_columns),
      as.numeric
    ),
    
    station = as.character(station),
    
    # Preserve the original hour values.
    hour = as.integer(hour),
    
    # Extract year and month from datetime.
    year = lubridate::year(datetime),
    month = lubridate::month(datetime),
    
    # Assign meteorological seasons.
    season = case_when(
      month %in% c(12, 1, 2) ~ "Winter",
      month %in% c(3, 4, 5) ~ "Spring",
      month %in% c(6, 7, 8) ~ "Summer",
      month %in% c(9, 10, 11) ~ "Autumn",
      TRUE ~ NA_character_
    )
  )

# Validate hourly values.

if (
  any(is.na(air_data$hour)) ||
  !all(air_data$hour %in% 0:23)
) {
  stop(
    "Invalid hourly values detected. ",
    "The hour column must contain values from 0 to 23."
  )
}

cat("\nDATASET DIMENSIONS:\n")
print(dim(air_data))

cat("\nNUMBER OF MONITORING STATIONS:\n")
print(n_distinct(air_data$station))

cat("\nHOURLY VALUE VALIDATION:\n")
print(table(air_data$hour, useNA = "ifany"))

cat("\nHOUR RANGE:\n")
print(range(air_data$hour, na.rm = TRUE))

# 6. OVERALL AIR QUALITY SUMMARY

overall_pollution_summary <- air_data %>%
  summarise(
    Total_Observations = n(),
    Number_of_Stations = n_distinct(station),
    
    Mean_PM2_5 = mean(pm2_5, na.rm = TRUE),
    Median_PM2_5 = median(pm2_5, na.rm = TRUE),
    Maximum_PM2_5 = max(pm2_5, na.rm = TRUE),
    
    Mean_PM10 = mean(pm10, na.rm = TRUE),
    Median_PM10 = median(pm10, na.rm = TRUE),
    Maximum_PM10 = max(pm10, na.rm = TRUE),
    
    Mean_SO2 = mean(so2, na.rm = TRUE),
    Mean_NO2 = mean(no2, na.rm = TRUE),
    Mean_CO = mean(co, na.rm = TRUE),
    Mean_O3 = mean(o3, na.rm = TRUE),
    
    Mean_Temperature = mean(temp, na.rm = TRUE),
    Mean_Wind_Speed = mean(wspm, na.rm = TRUE)
  )

write.csv(
  overall_pollution_summary,
  file.path(tables_path, "11_overall_pollution_summary.csv"),
  row.names = FALSE
)

cat("\n=== OVERALL POLLUTION SUMMARY ===\n")
print(overall_pollution_summary)


# 7. MONITORING STATION INSIGHTS

station_insights <- air_data %>%
  group_by(station) %>%
  summarise(
    Observation_Count = n(),
    
    Mean_PM2_5 = mean(pm2_5, na.rm = TRUE),
    Median_PM2_5 = median(pm2_5, na.rm = TRUE),
    Maximum_PM2_5 = max(pm2_5, na.rm = TRUE),
    
    Mean_PM10 = mean(pm10, na.rm = TRUE),
    Mean_NO2 = mean(no2, na.rm = TRUE),
    Mean_SO2 = mean(so2, na.rm = TRUE),
    
    Mean_Temperature = mean(temp, na.rm = TRUE),
    Mean_Wind_Speed = mean(wspm, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  arrange(desc(Mean_PM2_5))

write.csv(
  station_insights,
  file.path(tables_path, "11_station_level_insights.csv"),
  row.names = FALSE
)

cat("\n=== STATION-LEVEL POLLUTION RANKING ===\n")
print(station_insights)


# Identify stations with the highest and lowest average PM2.5.

highest_pm25_station <- station_insights %>%
  slice_max(
    Mean_PM2_5,
    n = 1,
    with_ties = FALSE
  )

lowest_pm25_station <- station_insights %>%
  slice_min(
    Mean_PM2_5,
    n = 1,
    with_ties = FALSE
  )

cat("\nStation with highest average PM2.5:\n")
print(highest_pm25_station)

cat("\nStation with lowest average PM2.5:\n")
print(lowest_pm25_station)

# 8. MONTHLY POLLUTION INSIGHTS

monthly_insights <- air_data %>%
  group_by(month) %>%
  summarise(
    Observation_Count = n(),
    
    Mean_PM2_5 = mean(pm2_5, na.rm = TRUE),
    Median_PM2_5 = median(pm2_5, na.rm = TRUE),
    
    Mean_PM10 = mean(pm10, na.rm = TRUE),
    Mean_NO2 = mean(no2, na.rm = TRUE),
    Mean_O3 = mean(o3, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  arrange(month) %>%
  mutate(
    Month_Name = month.name[month]
  )

write.csv(
  monthly_insights,
  file.path(tables_path, "11_monthly_pollution_insights.csv"),
  row.names = FALSE
)

cat("\n=== MONTHLY POLLUTION INSIGHTS ===\n")
print(monthly_insights)


# Identify the month with the highest and lowest average PM2.5.

highest_pm25_month <- monthly_insights %>%
  slice_max(
    Mean_PM2_5,
    n = 1,
    with_ties = FALSE
  )

lowest_pm25_month <- monthly_insights %>%
  slice_min(
    Mean_PM2_5,
    n = 1,
    with_ties = FALSE
  )

cat("\nMonth with highest average PM2.5:\n")
print(highest_pm25_month)

cat("\nMonth with lowest average PM2.5:\n")
print(lowest_pm25_month)

# 9. SEASONAL POLLUTION INSIGHTS

seasonal_insights <- air_data %>%
  group_by(season) %>%
  summarise(
    Observation_Count = n(),
    
    Mean_PM2_5 = mean(pm2_5, na.rm = TRUE),
    Median_PM2_5 = median(pm2_5, na.rm = TRUE),
    
    Mean_PM10 = mean(pm10, na.rm = TRUE),
    Mean_NO2 = mean(no2, na.rm = TRUE),
    Mean_SO2 = mean(so2, na.rm = TRUE),
    Mean_O3 = mean(o3, na.rm = TRUE),
    
    Mean_Temperature = mean(temp, na.rm = TRUE),
    Mean_Wind_Speed = mean(wspm, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  arrange(desc(Mean_PM2_5))

write.csv(
  seasonal_insights,
  file.path(tables_path, "11_seasonal_pollution_insights.csv"),
  row.names = FALSE
)

cat("\n=== SEASONAL POLLUTION INSIGHTS ===\n")
print(seasonal_insights)


# 10. WEATHER AND POLLUTION RELATIONSHIPS

weather_pollution_data <- air_data %>%
  select(
    pm2_5,
    pm10,
    so2,
    no2,
    co,
    o3,
    temp,
    pres,
    dewp,
    rain,
    wspm
  )

weather_correlation_matrix <- cor(
  weather_pollution_data,
  use = "pairwise.complete.obs",
  method = "pearson"
)

weather_correlation_df <- as.data.frame(
  weather_correlation_matrix
)

weather_correlation_df <- tibble::rownames_to_column(
  weather_correlation_df,
  var = "Variable"
)

write.csv(
  weather_correlation_df,
  file.path(tables_path, "11_weather_pollution_correlations.csv"),
  row.names = FALSE
)

cat("\n=== CORRELATION OF WEATHER AND POLLUTANTS ===\n")
print(weather_correlation_matrix)

# 11. HOURLY POLLUTION PATTERNS

# Group observations using the original hour variable.
# This produces 24 groups, representing hours 0 to 23.

hourly_insights <- air_data %>%
  group_by(hour) %>%
  summarise(
    Observation_Count = n(),
    
    Mean_PM2_5 = mean(pm2_5, na.rm = TRUE),
    Mean_PM10 = mean(pm10, na.rm = TRUE),
    Mean_NO2 = mean(no2, na.rm = TRUE),
    Mean_O3 = mean(o3, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  arrange(hour)

# Confirm that all 24 hourly groups were generated.

if (nrow(hourly_insights) != 24) {
  stop(
    "Hourly analysis did not produce 24 groups. ",
    "Please check the hour column."
  )
}

write.csv(
  hourly_insights,
  file.path(tables_path, "11_hourly_pollution_insights.csv"),
  row.names = FALSE
)

cat("\n=== HOURLY POLLUTION INSIGHTS ===\n")
print(hourly_insights)

# 12. GENERATE DATA-DRIVEN RECOMMENDATIONS

# Recommendations are derived from observed dataset patterns.
# They are exploratory suggestions, not causal conclusions.

recommendations <- tibble(
  Insight_Area = character(),
  Evidence = character(),
  Recommendation = character()
)

# Station-specific recommendation

recommendations <- bind_rows(
  recommendations,
  tibble(
    Insight_Area = "Monitoring Station Prioritisation",
    
    Evidence = paste0(
      highest_pm25_station$station,
      " recorded the highest average PM2.5 level among stations."
    ),
    
    Recommendation = paste0(
      "Prioritise further investigation and pollution mitigation ",
      "planning around monitoring station ",
      highest_pm25_station$station,
      "."
    )
  )
)

# Seasonal recommendation

recommendations <- bind_rows(
  recommendations,
  tibble(
    Insight_Area = "Seasonal Pollution Management",
    
    Evidence = paste0(
      seasonal_insights$season[1],
      " recorded the highest average PM2.5 concentration among seasons."
    ),
    
    Recommendation = paste0(
      "Increase monitoring and public pollution advisories during ",
      seasonal_insights$season[1],
      ", subject to confirmation from additional years of data."
    )
  )
)

# Monthly recommendation

recommendations <- bind_rows(
  recommendations,
  tibble(
    Insight_Area = "Monthly Monitoring",
    
    Evidence = paste0(
      highest_pm25_month$Month_Name,
      " recorded the highest average PM2.5 concentration among months."
    ),
    
    Recommendation = paste0(
      "Consider intensified monitoring during ",
      highest_pm25_month$Month_Name,
      " to identify recurring pollution patterns."
    )
  )
)

# Wind speed relationship

wind_pm25_correlation <- cor(
  air_data$wspm,
  air_data$pm2_5,
  use = "complete.obs"
)

recommendations <- bind_rows(
  recommendations,
  tibble(
    Insight_Area = "Weather-Related Pollution Analysis",
    
    Evidence = paste0(
      "Pearson correlation between wind speed and PM2.5 is ",
      round(wind_pm25_correlation, 3),
      "."
    ),
    
    Recommendation = paste0(
      "Include wind speed and wind direction in further pollution ",
      "forecasting and environmental analysis. Correlation alone ",
      "does not establish causation."
    )
  )
)


write.csv(
  recommendations,
  file.path(tables_path, "11_business_recommendations.csv"),
  row.names = FALSE
)

cat("\n=== DATA-DRIVEN RECOMMENDATIONS ===\n")
print(recommendations)


# 13. VISUALISATION: STATION PM2.5 COMPARISON

station_pm25_plot <- ggplot(
  station_insights,
  aes(
    x = reorder(station, Mean_PM2_5),
    y = Mean_PM2_5
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Average PM2.5 Concentration by Monitoring Station",
    subtitle = "Stations are ranked by average PM2.5 concentration",
    x = "Monitoring Station",
    y = "Average PM2.5 Concentration"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(figures_path, "11_station_pm25_insights.png"),
  station_pm25_plot,
  width = 10,
  height = 7,
  dpi = 300
)

# 14. VISUALISATION: MONTHLY PM2.5 TREND

monthly_pm25_plot <- ggplot(
  monthly_insights,
  aes(
    x = month,
    y = Mean_PM2_5
  )
) +
  geom_line(
    linewidth = 1,
    color = "steelblue",
    group = 1
  ) +
  geom_point(
    size = 3,
    color = "darkred"
  ) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month.abb
  ) +
  labs(
    title = "Monthly Average PM2.5 Trend",
    subtitle = "Average PM2.5 concentration by calendar month",
    x = "Month",
    y = "Average PM2.5 Concentration"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(figures_path, "11_monthly_pm25_trend.png"),
  monthly_pm25_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# 15. VISUALISATION: SEASONAL PM2.5 COMPARISON

seasonal_pm25_plot <- ggplot(
  seasonal_insights,
  aes(
    x = reorder(season, Mean_PM2_5),
    y = Mean_PM2_5
  )
) +
  geom_col(fill = "darkorange") +
  coord_flip() +
  labs(
    title = "Average PM2.5 Concentration by Season",
    subtitle = "Seasonal comparison of observed pollution levels",
    x = "Season",
    y = "Average PM2.5 Concentration"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(figures_path, "11_seasonal_pm25_comparison.png"),
  seasonal_pm25_plot,
  width = 9,
  height = 5,
  dpi = 300
)


# 16. VISUALISATION: HOURLY PM2.5 PATTERN

hourly_pm25_plot <- ggplot(
  hourly_insights,
  aes(
    x = hour,
    y = Mean_PM2_5
  )
) +
  geom_line(
    linewidth = 1,
    color = "purple",
    group = 1
  ) +
  geom_point(
    size = 2,
    color = "darkred"
  ) +
  scale_x_continuous(
    breaks = seq(0, 23, by = 2)
  ) +
  labs(
    title = "Hourly PM2.5 Pollution Pattern",
    subtitle = "Average PM2.5 concentration across hours of the day",
    x = "Hour of Day",
    y = "Average PM2.5 Concentration"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold")
  )

ggsave(
  file.path(figures_path, "11_hourly_pm25_pattern.png"),
  hourly_pm25_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# 17. VISUALISATION: WEATHER CORRELATION HEATMAP

weather_correlation_long <- as.data.frame(
  as.table(weather_correlation_matrix)
) %>%
  rename(
    Variable_1 = Var1,
    Variable_2 = Var2,
    Correlation = Freq
  )

weather_correlation_plot <- ggplot(
  weather_correlation_long,
  aes(
    x = Variable_1,
    y = Variable_2,
    fill = Correlation
  )
) +
  geom_tile() +
  geom_text(
    aes(label = round(Correlation, 2)),
    size = 2.8
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Weather and Air Pollution Correlation Heatmap",
    subtitle = "Pearson correlation coefficients",
    x = "Variable",
    y = "Variable",
    fill = "Correlation"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

ggsave(
  file.path(figures_path, "11_weather_pollution_heatmap.png"),
  weather_correlation_plot,
  width = 11,
  height = 9,
  dpi = 300
)


# 18. SAVE INSIGHTS OBJECT

business_insights <- list(
  Overall_Summary = overall_pollution_summary,
  Station_Insights = station_insights,
  Monthly_Insights = monthly_insights,
  Seasonal_Insights = seasonal_insights,
  Hourly_Insights = hourly_insights,
  Correlation_Matrix = weather_correlation_matrix,
  Recommendations = recommendations
)

saveRDS(
  business_insights,
  file.path(models_path, "11_business_insights.rds")
)


# 19. FINAL OUTPUT SUMMARY

cat("\n")
cat("BUSINESS INSIGHTS SCRIPT COMPLETED SUCCESSFULLY\n")

cat("\nTables saved in:\n")
cat(tables_path, "\n")

cat("\nFigures saved in:\n")
cat(figures_path, "\n")

cat("\nGenerated table files:\n")
cat("- 11_overall_pollution_summary.csv\n")
cat("- 11_station_level_insights.csv\n")
cat("- 11_monthly_pollution_insights.csv\n")
cat("- 11_seasonal_pollution_insights.csv\n")
cat("- 11_weather_pollution_correlations.csv\n")
cat("- 11_hourly_pollution_insights.csv\n")
cat("- 11_business_recommendations.csv\n")

cat("\nGenerated figures:\n")
cat("- 11_station_pm25_insights.png\n")
cat("- 11_monthly_pm25_trend.png\n")
cat("- 11_seasonal_pm25_comparison.png\n")
cat("- 11_hourly_pm25_pattern.png\n")
cat("- 11_weather_pollution_heatmap.png\n")

cat("\nBusiness insights RDS saved:\n")
cat(file.path(models_path, "11_business_insights.rds"), "\n")
