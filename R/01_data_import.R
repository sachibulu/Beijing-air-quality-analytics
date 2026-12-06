
# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 01_data_import.R
# PURPOSE: Import and combine the 12 monitoring station datasets

library(tidyverse)
library(janitor)
library(lubridate)
library(here)

# 1. Define paths
raw_path <- here("data", "raw")
processed_path <- here("data", "processed")

# 2. Find all station CSV files
csv_files <- list.files(
  path = raw_path,
  pattern = "\\.csv$",
  full.names = TRUE
)

# 3. Validate the number of files
if (length(csv_files) != 12) {
  stop("Expected 12 station CSV files. Check data/raw.")
}

# 4. Import and combine datasets
air_quality <- purrr::map_dfr(
  csv_files,
  function(file) {
    readr::read_csv(
      file,
      show_col_types = FALSE
    ) |>
      janitor::clean_names()
  }
)

# 5. Create a datetime variable
air_quality <- air_quality |>
  mutate(
    datetime = lubridate::make_datetime(
      year, month, day, hour
    )
  )

# 6. Arrange records
air_quality <- air_quality |>
  arrange(station, datetime)

# 7. Save combined dataset
readr::write_csv(
  air_quality,
  here("data", "processed", "air_quality_combined.csv")
)

# 8. Display import information
cat("DATA IMPORT COMPLETED\n")
cat("Number of station files:", length(csv_files), "\n")
cat("Total observations:", nrow(air_quality), "\n")
cat("Total variables:", ncol(air_quality), "\n")

print(names(air_quality))
print(head(air_quality))
