
# SCRIPT: 02_data_validation.R
# PURPOSE: Assess dataset quality

library(tidyverse)
library(here)

data_path <- here(
  "data", "processed", "air_quality_combined.csv"
)

air_quality <- read_csv(
  data_path,
  show_col_types = FALSE
)

tables_path <- here("outputs", "tables")

# 1. Dataset dimensions
cat("DATASET DIMENSIONS\n")
print(dim(air_quality))

# 2. Column information
cat("DATA STRUCTURE\n")
glimpse(air_quality)

# 3. Missing values
missing_summary <- air_quality |>
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Missing_Count"
  ) |>
  mutate(
    Missing_Percentage =
      Missing_Count / nrow(air_quality) * 100
  )

print(missing_summary)

write_csv(
  missing_summary,
  file.path(tables_path, "missing_values.csv")
)

# 4. Exact duplicate records
duplicate_count <- sum(duplicated(air_quality))

cat("Exact duplicate rows:", duplicate_count, "\n")

# 5. Duplicate station-date-time combinations
duplicate_timestamps <- air_quality |>
  count(station, datetime) |>
  filter(n > 1)

cat(
  "Duplicate station timestamps:",
  nrow(duplicate_timestamps),
  "\n"
)

write_csv(
  duplicate_timestamps,
  file.path(tables_path, "duplicate_timestamps.csv")
)

# 6. Summary statistics
print(summary(air_quality))

write_csv(
  summary(air_quality) |>
    as.data.frame() |>
    rownames_to_column("Statistic"),
  file.path(tables_path, "dataset_summary.csv")
)

cat("VALIDATION COMPLETED\n")
