# Lil fake script to test the extraction protocols
source("dev/load_project.R")
library(tidyverse)

# 1) Ollama setup

config <- ollama_config()
#ollama_model_list()
model <- "llama3.2:3b"

# Write this into a check
status <- ollama_status(config)
if (!status$reachable) {
  ollama_start()
  # if it persists, something is up
  if (!status$reachable) {
    stop(
      "Start your local Ollama service before running this script.",
      call. = FALSE
    )
  }
}
# try an installed model
if (!ollama_model_installed(model, config)) {
  stop(
    "The selected model is not installed: ",
    model,
    ". Choose a model from ollama_model_list(config).",
    call. = FALSE
  )
}

# 2) Write a synthetic df, one that works and one that shouldn't
synthetic_data <- tibble::tibble(
  test_case = c("live_extraction", "unsupported_candidate"),

  comments = c(
    paste(
      "The patient was admitted to hospital for dehydration.",
      "Pneumonia was explicitly ruled out.",
      "Exposure at school was suspected but not confirmed."
    ),
    "Hospitalization and exposure setting were not documented."
  ),

  hospitalized = c(
    "Hospital admission documented.",
    NA_character_
  ),

  pneumonia = c(
    "Pneumonia explicitly ruled out.",
    NA_character_
  ),

  transmission_setting = c(
    "School exposure suspected, not confirmed.",
    NA_character_
  )
)


# 3. Prepare combined extraction plan

plan <- chatvpd_plan(
  # mapping df cols to standardized cols
  inputs = list(
    comments = synthetic_data$comments,
    hospitalized = synthetic_data$hospitalized,
    pneumonia = synthetic_data$pneumonia,
    transmission_setting = synthetic_data$transmission_setting
  ),
  # extraction protocols to run
  extractions = c("hospital_notes", "transmission")
)

live_result <- chatvpd_run_row(
  row_plan = plan$rows[[1]],
  configs = plan$configs,
  model = model,
  config = config
)

bad_result <- chatvpd_run_row(
  row_plan = plan$rows[[2]],
  configs = plan$configs,
  model = model,
  config = config
)

# Print results
result.print <- function(result) {
  cat("\nOverall status:", result$status, "\n")
  cat("Model:", result$request$model, "\n")
  cat("Request attempts:", result$request$attempts, "\n")
  cat("Elapsed seconds:", result$request$elapsed_seconds, "\n")

  for (name in names(result$extractions)) {
    extraction <- result$extractions[[name]]

    cat("\n---", name, "---\n")
    cat("Status:", extraction$status, "\n")
    cat("Accepted value:\n")
    print(extraction$value)

    cat("Evidence:\n")
    print(extraction$evidence)

    cat("Issues:\n")
    print(extraction$issues)

    if (identical(extraction$status, "validation_error")) {
      cat("Rejected candidate:\n")
      print(extraction$candidate)
    }
  }
}
