
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 09_classification.R
# PURPOSE: Classify next-hour PM2.5 pollution levels

library(tidyverse)
library(lubridate)
library(rpart)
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

categorical_variables <- c(
  "weekday",
  "season",
  "station",
  "wd"
)

model_data <- features |>
  select(
    datetime,
    next_datetime,
    all_of(predictor_variables),
    pm25_next_hour
  ) |>
  mutate(
    across(
      all_of(categorical_variables),
      as.factor
    )
  ) |>
  drop_na()

cat("CLASSIFICATION DATA PREPARATION\n")

cat("Complete observations:", nrow(model_data), "\n")

# 3. CHRONOLOGICAL TRAIN-TEST SPLIT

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

# 4. CREATE HIGH / NORMAL CLASS LABELS

# Calculate the high-pollution threshold using training data only.
# The 75th percentile identifies the upper quarter of training targets.

high_threshold <- quantile(
  train_data$pm25_next_hour,
  probs = 0.75,
  na.rm = TRUE,
  names = FALSE
)

cat(
  "\n75th percentile PM2.5 threshold:",
  round(high_threshold, 2),
  "\n"
)

train_data <- train_data |>
  mutate(
    pollution_class = if_else(
      pm25_next_hour > high_threshold,
      "High",
      "Normal"
    ),
    pollution_class = factor(
      pollution_class,
      levels = c("Normal", "High")
    )
  )

test_data <- test_data |>
  mutate(
    pollution_class = if_else(
      pm25_next_hour > high_threshold,
      "High",
      "Normal"
    ),
    pollution_class = factor(
      pollution_class,
      levels = c("Normal", "High")
    )
  )

cat("\nTRAINING CLASS DISTRIBUTION:\n")
print(count(train_data, pollution_class))

cat("\nTESTING CLASS DISTRIBUTION:\n")
print(count(test_data, pollution_class))

# 5. DEFINE CLASSIFICATION FORMULA

classification_formula <- as.formula(
  paste(
    "pollution_class ~",
    paste(
      predictor_variables,
      collapse = " + "
    )
  )
)

# 6. TRAIN DECISION TREE CLASSIFIER

set.seed(123)

decision_tree_model <- rpart(
  classification_formula,
  data = train_data,
  method = "class",
  control = rpart.control(
    cp = 0.001,
    maxdepth = 10,
    minsplit = 20
  )
)

# Predict classes on the test dataset

decision_tree_predictions <- predict(
  decision_tree_model,
  newdata = test_data,
  type = "class"
)

decision_tree_predictions <- factor(
  decision_tree_predictions,
  levels = c("Normal", "High")
)

cat("\nDECISION TREE MODEL COMPLETED\n")

# 7. TRAIN RANDOM FOREST CLASSIFIER

# Reduce training workload for performance.
# Maximum training sample: 50,000 observations.
# Number of trees: 100.

set.seed(123)

rf_sample_size <- min(
  50000,
  nrow(train_data)
)

rf_training_data <- train_data |>
  slice_sample(
    n = rf_sample_size
  )

cat(
  "\nRandom Forest training sample:",
  nrow(rf_training_data),
  "\n"
)

set.seed(123)

random_forest_model <- randomForest(
  classification_formula,
  data = rf_training_data,
  ntree = 100,
  importance = TRUE
)

# Predict classes on the test dataset

random_forest_predictions <- predict(
  random_forest_model,
  newdata = test_data,
  type = "class"
)

random_forest_predictions <- factor(
  random_forest_predictions,
  levels = c("Normal", "High")
)

cat("\nRANDOM FOREST CLASSIFIER COMPLETED\n")

# 8. DEFINE CLASSIFICATION EVALUATION METRICS

calculate_classification_metrics <- function(
    actual,
    predicted,
    model_name
) {
  
  # Confusion matrix components
  
  true_positive <- sum(
    actual == "High" & predicted == "High"
  )
  
  true_negative <- sum(
    actual == "Normal" & predicted == "Normal"
  )
  
  false_positive <- sum(
    actual == "Normal" & predicted == "High"
  )
  
  false_negative <- sum(
    actual == "High" & predicted == "Normal"
  )
  
  # Accuracy
  
  accuracy <- (
    true_positive + true_negative
  ) / length(actual)
  
  # Precision
  
  precision <- ifelse(
    true_positive + false_positive == 0,
    0,
    true_positive /
      (true_positive + false_positive)
  )
  
  # Recall / Sensitivity
  
  recall <- ifelse(
    true_positive + false_negative == 0,
    0,
    true_positive /
      (true_positive + false_negative)
  )
  
  # F1-score
  
  f1_score <- ifelse(
    precision + recall == 0,
    0,
    2 * precision * recall /
      (precision + recall)
  )
  
  # Specificity
  
  specificity <- ifelse(
    true_negative + false_positive == 0,
    0,
    true_negative /
      (true_negative + false_positive)
  )
  
  tibble(
    Model = model_name,
    Accuracy = accuracy,
    Precision = precision,
    Recall = recall,
    F1_Score = f1_score,
    Specificity = specificity
  )
}

actual_classes <- test_data$pollution_class

# 9. EVALUATE DECISION TREE

decision_tree_metrics <- calculate_classification_metrics(
  actual_classes,
  decision_tree_predictions,
  "Decision Tree (CART)"
)

# 10. EVALUATE RANDOM FOREST

random_forest_metrics <- calculate_classification_metrics(
  actual_classes,
  random_forest_predictions,
  "Random Forest Classifier"
)

# 11. COMBINE MODEL EVALUATION RESULTS

classification_results <- bind_rows(
  decision_tree_metrics,
  random_forest_metrics
) |>
  arrange(desc(F1_Score))

cat("CLASSIFICATION MODEL EVALUATION\n")

print(
  classification_results |>
    mutate(
      across(
        c(
          Accuracy,
          Precision,
          Recall,
          F1_Score,
          Specificity
        ),
        ~ round(.x, 4)
      )
    )
)

# 12. CREATE CONFUSION MATRICES

decision_tree_confusion <- table(
  Actual = actual_classes,
  Predicted = decision_tree_predictions
)

random_forest_confusion <- table(
  Actual = actual_classes,
  Predicted = random_forest_predictions
)

cat("\nDECISION TREE CONFUSION MATRIX:\n")
print(decision_tree_confusion)

cat("\nRANDOM FOREST CONFUSION MATRIX:\n")
print(random_forest_confusion)

# 13. SAVE CLASSIFICATION PREDICTIONS

prediction_results <- tibble(
  datetime = test_data$datetime,
  actual_pm25 = test_data$pm25_next_hour,
  actual_class = actual_classes,
  decision_tree_prediction = decision_tree_predictions,
  random_forest_prediction = random_forest_predictions
)

# 14. RANDOM FOREST VARIABLE IMPORTANCE

importance_matrix <- importance(
  random_forest_model,
  type = 2
)

importance_results <- as.data.frame(
  importance_matrix
) |>
  rownames_to_column("Variable") |>
  arrange(desc(MeanDecreaseGini))

cat("\nRANDOM FOREST VARIABLE IMPORTANCE:\n")
print(importance_results)

# 15. CREATE OUTPUT DIRECTORIES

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

# 16. VISUALISATION 1: CLASSIFICATION PERFORMANCE

performance_plot <- classification_results |>
  pivot_longer(
    cols = c(
      Accuracy,
      Precision,
      Recall,
      F1_Score,
      Specificity
    ),
    names_to = "Metric",
    values_to = "Score"
  ) |>
  ggplot(
    aes(
      x = Model,
      y = Score,
      fill = Model
    )
  ) +
  geom_col(
    show.legend = FALSE
  ) +
  facet_wrap(
    ~ Metric
  ) +
  coord_cartesian(
    ylim = c(0, 1)
  ) +
  labs(
    title = "Classification Model Performance Comparison",
    x = "Classification model",
    y = "Performance score"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 25,
      hjust = 1
    )
  )

ggsave(
  "outputs/figures/15_classification_performance.png",
  performance_plot,
  width = 12,
  height = 7,
  dpi = 300
)

# 17. VISUALISATION 2: CONFUSION MATRIX HEATMAP

confusion_data <- bind_rows(
  as.data.frame(decision_tree_confusion) |>
    mutate(
      Model = "Decision Tree (CART)"
    ),
  as.data.frame(random_forest_confusion) |>
    mutate(
      Model = "Random Forest Classifier"
    )
)

confusion_plot <- ggplot(
  confusion_data,
  aes(
    x = Predicted,
    y = Actual,
    fill = Freq
  )
) +
  geom_tile(
    colour = "white"
  ) +
  geom_text(
    aes(
      label = Freq
    ),
    size = 4
  ) +
  facet_wrap(
    ~ Model
  ) +
  labs(
    title = "Classification Confusion Matrices",
    x = "Predicted class",
    y = "Actual class",
    fill = "Count"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/16_classification_confusion_matrices.png",
  confusion_plot,
  width = 10,
  height = 6,
  dpi = 300
)

# 18. VISUALISATION 3: RANDOM FOREST VARIABLE IMPORTANCE

importance_plot <- importance_results |>
  slice_max(
    order_by = MeanDecreaseGini,
    n = 15
  ) |>
  ggplot(
    aes(
      x = reorder(
        Variable,
        MeanDecreaseGini
      ),
      y = MeanDecreaseGini
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Random Forest Classification Variable Importance",
    x = "Predictor variable",
    y = "Mean Decrease in Gini"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/17_classification_variable_importance.png",
  importance_plot,
  width = 9,
  height = 7,
  dpi = 300
)

# 19. SAVE EVALUATION TABLES

write_csv(
  classification_results,
  "outputs/tables/classification_model_comparison.csv"
)

write_csv(
  prediction_results,
  "outputs/tables/classification_predictions.csv"
)

write_csv(
  importance_results,
  "outputs/tables/classification_variable_importance.csv"
)

write_csv(
  as.data.frame(decision_tree_confusion) |>
    mutate(
      Model = "Decision Tree (CART)"
    ),
  "outputs/tables/decision_tree_confusion_matrix.csv"
)

write_csv(
  as.data.frame(random_forest_confusion) |>
    mutate(
      Model = "Random Forest Classifier"
    ),
  "outputs/tables/random_forest_confusion_matrix.csv"
)

# 20. SAVE TRAINED MODELS

saveRDS(
  decision_tree_model,
  "outputs/models/decision_tree_classifier.rds"
)

saveRDS(
  random_forest_model,
  "outputs/models/random_forest_classifier.rds"
)

# 21. SAVE CLASSIFICATION SETUP

saveRDS(
  list(
    cutoff = cutoff,
    high_threshold = high_threshold,
    training_rows = nrow(train_data),
    testing_rows = nrow(test_data),
    random_forest_training_rows = nrow(rf_training_data),
    predictors = predictor_variables,
    target = "pollution_class",
    positive_class = "High"
  ),
  "outputs/models/classification_setup.rds"
)

# 22. FINAL SUMMARY

cat("CLASSIFICATION ANALYSIS COMPLETED\n")

cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")

cat(
  "High pollution threshold:",
  round(high_threshold, 2),
  "\n"
)

cat(
  "Random Forest training sample:",
  nrow(rf_training_data),
  "\n"
)

cat("\nFINAL CLASSIFICATION MODEL COMPARISON:\n")
print(classification_results)

cat("\nCLASSIFICATION OUTPUTS SAVED SUCCESSFULLY\n")
