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

# 2) Write a synthetic row of data
# This is a hospitalization extraction for a patient that did not have pneumonia
synthetic_row <- tibble::tibble(
  comments = paste(
    "The patient was admitted to hospital for dehydration.",
    "Pneumonia was explicitly ruled out.",
    "Exposure at school was suspected but not confirmed."
  ),
  hospitalized = "Hospital admission documented.",
  pneumonia = "Pneumonia explicitly ruled out.",
  transmission_setting = "School exposure suspected, not confirmed."
)

# 3. Prepare combined extraction plan

plan <- chatvpd_plan(
  # standardized inputs our our df$input_col
  inputs = list(
    comments = synthetic_row$comments,
    hospitalized = synthetic_row$hospitalized,
    pneumonia = synthetic_row$pneumonia,
    transmission_setting = synthetic_row$transmission_setting
  ),
  # we are running hospital_notes and transmission extraction operations
  extractions = c("hospital_notes", "transmission")
)

result <- chatvpd_run_row(
  row_plan = plan$rows[[1]],
  configs = plan$configs,
  model = model,
  config = config,
  max_tokens = 2048,
  seed = 123
)

# Print results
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
