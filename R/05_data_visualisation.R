
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 05_data_visualisation.R
# PURPOSE: Generate analytical visualisations of air quality patterns

library(tidyverse)
library(lubridate)

# 1. Load cleaned data

air_quality <- read_csv(
  "data/processed/air_quality_cleaned.csv",
  show_col_types = FALSE
) |>
  mutate(
    datetime = as.POSIXct(datetime),
    station = as.factor(station)
  )

# 2. Ensure output directory exists

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# 3. Create a representative sample for scatterplots

set.seed(123)

plot_sample <- air_quality |>
  filter(!is.na(pm2_5)) |>
  slice_sample(n = min(15000, nrow(
    filter(air_quality, !is.na(pm2_5))
  )))

# VISUALISATION 1: PM2.5 DISTRIBUTION

p1 <- ggplot(
  air_quality,
  aes(x = pm2_5)
) +
  geom_histogram(
    bins = 50,
    fill = "steelblue",
    colour = "white",
    na.rm = TRUE
  ) +
  labs(
    title = "Distribution of PM2.5 Concentrations",
    subtitle = "Across all monitoring stations",
    x = "PM2.5 concentration (µg/m³)",
    y = "Frequency"
  ) +
  theme_minimal()

# VISUALISATION 2: PM2.5 ACROSS MONITORING STATIONS

p2 <- ggplot(
  air_quality,
  aes(
    x = reorder(station, pm2_5, FUN = median, na.rm = TRUE),
    y = pm2_5
  )
) +
  geom_boxplot(
    fill = "darkseagreen3",
    outlier.alpha = 0.1,
    na.rm = TRUE
  ) +
  coord_flip() +
  labs(
    title = "PM2.5 Distribution Across Monitoring Stations",
    subtitle = "Comparison of station-level pollution distributions",
    x = "Monitoring station",
    y = "PM2.5 concentration (µg/m³)"
  ) +
  theme_minimal()

# VISUALISATION 3: MONTHLY PM2.5 TREND

monthly_data <- air_quality |>
  mutate(
    month_date = floor_date(datetime, "month")
  ) |>
  group_by(month_date) |>
  summarise(
    mean_pm25 = mean(pm2_5, na.rm = TRUE),
    .groups = "drop"
  )

p3 <- ggplot(
  monthly_data,
  aes(x = month_date, y = mean_pm25)
) +
  geom_line(
    colour = "steelblue",
    linewidth = 0.8
  ) +
  geom_point(size = 1.5) +
  labs(
    title = "Monthly PM2.5 Concentration Trend",
    x = "Month",
    y = "Average PM2.5 (µg/m³)"
  ) +
  theme_minimal()

# VISUALISATION 4: TEMPERATURE VS PM2.5

p4 <- ggplot(
  plot_sample,
  aes(x = temp, y = pm2_5)
) +
  geom_point(alpha = 0.15) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    colour = "red"
  ) +
  labs(
    title = "Relationship Between Temperature and PM2.5",
    x = "Temperature (°C)",
    y = "PM2.5 concentration (µg/m³)"
  ) +
  theme_minimal()

# VISUALISATION 5: DEW POINT VS PM2.5

p5 <- ggplot(
  plot_sample,
  aes(x = dewp, y = pm2_5)
) +
  geom_point(alpha = 0.15) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    colour = "darkgreen"
  ) +
  labs(
    title = "Relationship Between Dew Point and PM2.5",
    x = "Dew point (°C)",
    y = "PM2.5 concentration (µg/m³)"
  ) +
  theme_minimal()

# VISUALISATION 6: WIND SPEED VS PM2.5

p6 <- ggplot(
  plot_sample,
  aes(x = wspm, y = pm2_5)
) +
  geom_point(alpha = 0.15) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    colour = "orange"
  ) +
  labs(
    title = "Relationship Between Wind Speed and PM2.5",
    x = "Wind speed (m/s)",
    y = "PM2.5 concentration (µg/m³)"
  ) +
  theme_minimal()

# VISUALISATION 7: HOURLY POLLUTION PATTERN

hourly_data <- air_quality |>
  group_by(hour) |>
  summarise(
    mean_pm25 = mean(pm2_5, na.rm = TRUE),
    .groups = "drop"
  )

p7 <- ggplot(
  hourly_data,
  aes(x = hour, y = mean_pm25)
) +
  geom_line(
    colour = "steelblue",
    linewidth = 0.8
  ) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "Average PM2.5 Concentration by Hour",
    x = "Hour of day",
    y = "Average PM2.5 (µg/m³)"
  ) +
  theme_minimal()

# VISUALISATION 8: CORRELATION HEATMAP

correlation_data <- air_quality |>
  select(
    pm2_5, pm10, so2, no2, co, o3,
    temp, dewp, pres, wspm, rain
  )

correlation_matrix <- cor(
  correlation_data,
  use = "pairwise.complete.obs"
)

correlation_long <- as.data.frame(
  as.table(correlation_matrix)
)

p8 <- ggplot(
  correlation_long,
  aes(
    x = Var1,
    y = Var2,
    fill = Freq
  )
) +
  geom_tile(colour = "white") +
  geom_text(
    aes(label = round(Freq, 2)),
    size = 3
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Correlation Between Air Quality Variables",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

# SAVE ALL EIGHT VISUALISATIONS

plots <- list(
  "01_pm25_distribution.png" = p1,
  "02_station_comparison.png" = p2,
  "03_monthly_trend.png" = p3,
  "04_temperature_pm25.png" = p4,
  "05_dewpoint_pm25.png" = p5,
  "06_wind_pm25.png" = p6,
  "07_hourly_pattern.png" = p7,
  "08_correlation_heatmap.png" = p8
)

for (filename in names(plots)) {
  
  ggsave(
    filename = file.path("outputs/figures", filename),
    plot = plots[[filename]],
    width = 10,
    height = 6,
    dpi = 300
  )
  
  cat("Saved:", filename, "\n")
}

cat("DATA VISUALISATION COMPLETED\n")
cat("Total visualisations:", length(plots), "\n")
