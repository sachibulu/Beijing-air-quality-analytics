# PROJECT: Beijing Air Quality Analytics
# SCRIPT: 00_main.R
# PURPOSE:
#   Execute the complete air quality analytics workflow in the correct order.

# 1. SET PROJECT ROOT

# Ensure the project root is the current working directory.
# Run this script from the project root.

# Set the correct project root
here::i_am("R/00_main.R")

project_root <- here::here()

cat("BEIJING AIR QUALITY ANALYTICS - MAIN WORKFLOW\n")

cat("\nProject root:\n")
cat(project_root, "\n")


# 2. DEFINE SCRIPT EXECUTION ORDER

scripts <- c(
  "R/01_data_import.R",
  "R/02_data_validation.R",
  "R/03_data_cleaning.R",
  "R/04_exploratory_analysis.R",
  "R/05_data_visualisation.R",
  "R/06_feature_engineering.R",
  "R/07_clustering.R",
  "R/08_regression.R",
  "R/09_classification.R",
  "R/10_model_evaluation.R",
  "R/11_business_insights.R"
)

# 3. CHECK THAT ALL SCRIPTS EXIST

missing_scripts <- scripts[
  !file.exists(here::here(scripts))
]

if (length(missing_scripts) > 0) {
  
  cat("\nERROR: The following scripts are missing:\n")
  
  print(missing_scripts)
  
  stop(
    "Please ensure all project scripts exist before running the workflow."
  )
}

# 4. CREATE OUTPUT DIRECTORIES

dir.create(
  here::here("data", "processed"),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  here::here("outputs", "figures"),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  here::here("outputs", "tables"),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  here::here("outputs", "models"),
  recursive = TRUE,
  showWarnings = FALSE
)

# 5. EXECUTE COMPLETE WORKFLOW

workflow_start_time <- Sys.time()

for (script in scripts) {
  
  cat("\n")
  cat("RUNNING:", script, "\n")
  
  script_start_time <- Sys.time()
  
  tryCatch(
    
    {
      
      # Execute the current script
      source(
        here::here(script),
        local = FALSE
      )
      
      script_end_time <- Sys.time()
      
      elapsed_time <- round(
        as.numeric(
          difftime(
            script_end_time,
            script_start_time,
            units = "secs"
          )
        ),
        2
      )
      
      cat("\nSUCCESS:", script, "\n")
      cat("Execution time:", elapsed_time, "seconds\n")
      
    },
    
    error = function(e) {
      
      cat("\nWORKFLOW FAILED!\n")
      cat("Failed script:", script, "\n")
      cat("Error message:", e$message, "\n")
      
      stop(
        paste(
          "Workflow stopped because",
          script,
          "failed."
        ),
        call. = FALSE
      )
      
    }
    
  )
}

# 6. WORKFLOW COMPLETION SUMMARY

workflow_end_time <- Sys.time()

total_execution_time <- round(
  as.numeric(
    difftime(
      workflow_end_time,
      workflow_start_time,
      units = "mins"
    )
  ),
  2
)

cat("\n")
cat("COMPLETE WORKFLOW EXECUTED SUCCESSFULLY\n")

cat("\nScripts executed:", length(scripts), "\n")

cat("\nTotal execution time:", total_execution_time, "minutes\n")

cat("\nOutput directories:\n")
cat("- data/processed\n")
cat("- outputs/figures\n")
cat("- outputs/tables\n")
cat("- outputs/models\n")

cat("\nAll scripts completed without errors.\n")
