# Auto-sourced by testthat
project_root <- normalizePath(
  testthat::test_path("..", ".."),
  winslash = "/",
  mustWork = TRUE
)

function_files <- c(
  "R/utils.R",
  "R/validation.R",
  "R/source_normalization.R",
  "R/config.R",
  "R/ollama_api.R",
  "R/ollama_installation.R",
  "R/ollama_models.R",
  "R/ollama_service.R",
  "R/system_check.R",
  "R/extraction_helpers.R",
  "R/extraction_configs/hospital_notes.R",
  "R/extraction_configs/transmission.R",
  "R/extraction_engine.R"
)

file_paths <- file.path(project_root, function_files)

missing_files <- function_files[!file.exists(file_paths)]

if (length(missing_files) > 0L) {
  stop(
    "Missing project files:\n  ",
    paste(missing_files, collapse = "\n  "),
    call. = FALSE
  )
}

for (file_path in file_paths) {
  source(file_path, local = TRUE)
}

rm(
  project_root,
  function_files,
  file_paths,
  missing_files,
  file_path
)
