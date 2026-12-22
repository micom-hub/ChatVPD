# dev/load_project.R
#
# Run from the ChatVPD repository root:
# source("dev/load_project.R")

function_files <- c(
  # Shared helpers and source processing
  "R/utils.R",
  "R/validation.R",
  "R/source_normalization.R",
  "R/extraction_helpers.R",

  # Local Ollama infrastructure
  "R/config.R",
  "R/ollama_api.R",
  "R/ollama_installation.R",
  "R/ollama_models.R",
  "R/ollama_service.R",
  "R/system_check.R",

  # Extraction operations
  "R/extraction_configs/hospital_notes.R",
  "R/extraction_configs/transmission.R",
  "R/extraction_engine.R"
)

missing_files <- function_files[!file.exists(function_files)]

if (length(missing_files) > 0L) {
  stop(
    "Missing project files. Run from the ChatVPD repository root:\n  ",
    paste(missing_files, collapse = "\n  "),
    call. = FALSE
  )
}

for (file in function_files) {
  source(file)
}

rm(function_files, missing_files, file)

message("ChatVPD development functions loaded.")