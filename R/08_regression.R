
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 08_regression.R
# PURPOSE: Predict next-hour PM2.5 using regression models

library(tidyverse)
library(lubridate)
library(randomForest)

# 1. LOAD ENGINEERED DATASET

features <- read_csv(
  "data/processed/air_quality_features.csv",
  show_col_types = FALSE
) |>
  mutate(
    datetime = as.POSIXct(datetime),
    next_datetime = as.POSIXct(next_datetime)
  )

# 2. SELECT PREDICTORS AND TARGET

model_data <- features |>
  select(
    datetime,
    next_datetime,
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
    wspm,
    pm25_lag1,
    pm25_lag2,
    hour,
    month,
    weekday,
    season,
    station,
    wd,
    pm25_next_hour
  ) |>
  mutate(
    station = as.factor(station),
    wd = as.factor(wd),
    weekday = as.factor(weekday),
    season = as.factor(season)
  ) |>
  drop_na()

cat("REGRESSION DATA PREPARATION\n")

cat("Complete observations:", nrow(model_data), "\n")

# 3. CHRONOLOGICAL TRAIN-TEST SPLIT

# The 80th percentile timestamp is used as the cutoff.
# Training targets occur on or before the cutoff.
# Testing observations begin after the cutoff.

cutoff <- quantile(
  unique(model_data$datetime),
  probs = 0.80,
  names = FALSE
)

train_data <- model_data |>
  filter(next_datetime <= cutoff)

test_data <- model_data |>
  filter(datetime > cutoff)

cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")
cat("Training cutoff:", as.character(cutoff), "\n")

if (nrow(train_data) == 0 || nrow(test_data) == 0) {
  stop("The chronological split produced an empty dataset.")
}

# 4. DEFINE PREDICTORS AND TARGET

predictor_variables <- c(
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
  "wspm",
  "pm25_lag1",
  "pm25_lag2",
  "hour",
  "month",
  "weekday",
  "season",
  "station",
  "wd"
)

target_variable <- "pm25_next_hour"

# 5. ALIGN CATEGORICAL LEVELS

categorical_variables <- c(
  "weekday",
  "season",
  "station",
  "wd"
)

for (variable in categorical_variables) {
  
  train_data[[variable]] <- factor(
    train_data[[variable]]
  )
  
  test_data[[variable]] <- factor(
    test_data[[variable]],
    levels = levels(train_data[[variable]])
  )
}

# Remove testing rows containing previously unseen factor levels.

test_data <- test_data |>
  drop_na(all_of(categorical_variables))

cat(
  "Testing observations after factor-level check:",
  nrow(test_data),
  "\n"
)

# 6. DEFINE EVALUATION METRICS

calculate_metrics <- function(actual, predicted, model_name) {
  
  rmse <- sqrt(
    mean((actual - predicted)^2)
  )
  
  mae <- mean(
    abs(actual - predicted)
  )
  
  r_squared <- 1 -
    sum((actual - predicted)^2) /
    sum((actual - mean(actual))^2)
  
  tibble(
    Model = model_name,
    RMSE = rmse,
    MAE = mae,
    R_Squared = r_squared
  )
}

actual_values <- test_data[[target_variable]]

# 7. PERSISTENCE BASELINE

# Baseline assumption:
# Next-hour PM2.5 equals the current PM2.5 concentration.

baseline_predictions <- test_data$pm2_5

baseline_metrics <- calculate_metrics(
  actual_values,
  baseline_predictions,
  "Persistence Baseline"
)

# 8. MULTIPLE LINEAR REGRESSION

regression_formula <- as.formula(
  paste(
    target_variable,
    "~",
    paste(
      predictor_variables,
      collapse = " + "
    )
  )
)

linear_model <- lm(
  regression_formula,
  data = train_data
)

linear_predictions <- predict(
  linear_model,
  newdata = test_data
)

linear_metrics <- calculate_metrics(
  actual_values,
  linear_predictions,
  "Multiple Linear Regression"
)


# 9. RANDOM FOREST REGRESSION

# Reduce computational workload while retaining
# a genuine Random Forest regression model.

set.seed(123)

rf_sample_size <- min(
  20000,
  nrow(train_data)
)

rf_training_data <- train_data |>
  slice_sample(n = rf_sample_size)

cat(
  "\nRandom Forest training sample:",
  nrow(rf_training_data),
  "\n"
)

cat("Training Random Forest with 50 trees...\n")

set.seed(123)

rf_model <- randomForest(
  regression_formula,
  data = rf_training_data,
  ntree = 50,
  importance = TRUE,
  do.trace = 10
)

cat("Random Forest training completed.\n")

rf_predictions <- predict(
  rf_model,
  newdata = test_data
)

rf_metrics <- calculate_metrics(
  actual_values,
  rf_predictions,
  "Random Forest Regression"
)

# 10. COMBINE MODEL EVALUATION RESULTS

regression_results <- bind_rows(
  baseline_metrics,
  linear_metrics,
  rf_metrics
) |>
  arrange(RMSE)

cat("REGRESSION MODEL EVALUATION\n")

print(
  regression_results |>
    mutate(
      across(
        c(RMSE, MAE, R_Squared),
        ~ round(.x, 4)
      )
    )
)

# 11. SAVE PREDICTIONS

prediction_results <- tibble(
  datetime = test_data$datetime,
  actual_pm25 = actual_values,
  baseline_prediction = baseline_predictions,
  linear_prediction = as.numeric(linear_predictions),
  random_forest_prediction = as.numeric(rf_predictions)
)

# 12. RANDOM FOREST VARIABLE IMPORTANCE

importance_results <- importance(
  rf_model,
  type = 1
) |>
  as.data.frame() |>
  rownames_to_column("Variable") |>
  rename(
    Percentage_Increase_MSE = `%IncMSE`
  ) |>
  arrange(desc(Percentage_Increase_MSE))

cat("\nRANDOM FOREST VARIABLE IMPORTANCE:\n")
print(importance_results)

# 13. CREATE OUTPUT DIRECTORIES

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/models",
  recursive = TRUE,
  showWarnings = FALSE
)

# 14. VISUALISATION 1: MODEL PERFORMANCE COMPARISON

performance_plot <- regression_results |>
  pivot_longer(
    cols = c(RMSE, MAE),
    names_to = "Metric",
    values_to = "Error"
  ) |>
  ggplot(
    aes(
      x = Model,
      y = Error,
      fill = Model
    )
  ) +
  geom_col(
    show.legend = FALSE
  ) +
  facet_wrap(
    ~ Metric,
    scales = "free_y"
  ) +
  labs(
    title = "Regression Model Performance Comparison",
    x = "Regression model",
    y = "Error"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 25,
      hjust = 1
    )
  )

ggsave(
  "outputs/figures/12_regression_performance.png",
  performance_plot,
  width = 11,
  height = 6,
  dpi = 300
)

# 15. VISUALISATION 2: ACTUAL VS PREDICTED PM2.5

set.seed(123)

plot_data <- prediction_results |>
  slice_sample(
    n = min(
      10000,
      nrow(prediction_results)
    )
  ) |>
  select(
    actual_pm25,
    linear_prediction,
    random_forest_prediction
  ) |>
  pivot_longer(
    cols = c(
      linear_prediction,
      random_forest_prediction
    ),
    names_to = "Model",
    values_to = "Predicted"
  ) |>
  mutate(
    Model = recode(
      Model,
      linear_prediction = "Multiple Linear Regression",
      random_forest_prediction = "Random Forest"
    )
  )

actual_prediction_plot <- ggplot(
  plot_data,
  aes(
    x = actual_pm25,
    y = Predicted
  )
) +
  geom_point(
    alpha = 0.3
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  facet_wrap(
    ~ Model
  ) +
  labs(
    title = "Actual vs Predicted Next-Hour PM2.5",
    x = "Actual PM2.5",
    y = "Predicted PM2.5"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/13_actual_vs_predicted.png",
  actual_prediction_plot,
  width = 11,
  height = 6,
  dpi = 300
)

# 16. VISUALISATION 3: RANDOM FOREST VARIABLE IMPORTANCE

importance_plot <- importance_results |>
  slice_max(
    order_by = Percentage_Increase_MSE,
    n = 15
  ) |>
  ggplot(
    aes(
      x = reorder(
        Variable,
        Percentage_Increase_MSE
      ),
      y = Percentage_Increase_MSE
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Random Forest Variable Importance",
    x = "Predictor variable",
    y = "% Increase in MSE"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/14_regression_variable_importance.png",
  importance_plot,
  width = 9,
  height = 7,
  dpi = 300
)

# 17. SAVE EVALUATION TABLES

write_csv(
  regression_results,
  "outputs/tables/regression_model_comparison.csv"
)

write_csv(
  prediction_results,
  "outputs/tables/regression_predictions.csv"
)

write_csv(
  importance_results,
  "outputs/tables/regression_variable_importance.csv"
)

# 18. SAVE TRAINED MODELS

saveRDS(
  linear_model,
  "outputs/models/multiple_linear_regression.rds"
)

saveRDS(
  rf_model,
  "outputs/models/random_forest_regression.rds"
)

# 19. SAVE REGRESSION SETUP

saveRDS(
  list(
    cutoff = cutoff,
    training_rows = nrow(train_data),
    testing_rows = nrow(test_data),
    random_forest_training_rows = nrow(rf_training_data),
    predictors = predictor_variables,
    target = target_variable
  ),
  "outputs/models/regression_setup.rds"
)

# 20. FINAL SUMMARY

cat("REGRESSION ANALYSIS COMPLETED\n")

cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")
cat(
  "Random Forest training sample:",
  nrow(rf_training_data),
  "\n"
)

cat("\nMODEL COMPARISON:\n")
print(regression_results)

cat("\nREGRESSION OUTPUTS SAVED SUCCESSFULLY\n")