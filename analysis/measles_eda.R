# File to explore the measles data structure
library(tidyverse)
source("dev/load_project.R")

dropbox_path <- "/Users/cameron/Library/CloudStorage/Dropbox-UniversityofMichigan/SPH-MICOM/PROJECTS/MISUPPORT/to_be_named_ollama_thing/20261217_measles_investigations.csv"

# Had to add locale encoding based on readr::guess_encoding
df <- read_csv(dropbox_path, locale = readr::locale(encoding = "ISO-8859-1"))
# analysis/inspect_measles_inputs.R
#
# Local inspection of the columns selected for the measles workflow.
# Source this script, then call the functions on your local data frame.
#
# This inventory does not print source values.

measles_source_columns <- function() {
  c(
    "InvestigationID",
    "Case_Status",
    "Onset_Date",
    "If_yes__Rash_Onset_Date",
    "Referral_Date",
    "County",
    "Sex",
    "Date_of_Birth",
    "Age",
    "Age_Units",
    "Patient_Hospitalized",
    "Comments_or_Additional_Inform",
    "Pneumonia_",
    "Thrombocytopenia_",
    "Other_Complications_",
    "If_yes__please_specify_",
    "Vaccinated___Received_measles",
    "Number_doses_received_ON_or_A",
    "Outbreak_Name",
    "Part_of_an_outbreak",
    "Transmission_Setting__Where_d",
    "Local_2",
    "Source_of_Exposure_for_curren",
    "Imported_",
    "Was_laboratory_testing_for_Me",
    "Was_other_laboratory_testing_",
    "If_yes__other_lab_result",
    "If_yes__specify_the_other_lab"
  )
}


inspect_measles_inputs <- function(data) {
  validate_data_frame(data)

  columns <- measles_source_columns()

  rows <- lapply(columns, function(column) {
    if (!column %in% names(data)) {
      return(tibble::tibble(
        column = column,
        present = FALSE,
        class = NA_character_,
        rows = nrow(data),
        missing_or_blank = NA_integer_,
        distinct_nonblank = NA_integer_,
        indexed_cells = NA_integer_,
        max_characters = NA_integer_
      ))
    }

    x <- data[[column]]

    if (!is.atomic(x) || !is.null(dim(x))) {
      stop(
        "Inspection expects atomic columns. Unsupported column: ",
        column,
        call. = FALSE
      )
    }

    text <- as.character(x)
    blank <- is.na(text) | trimws(text) == ""
    populated <- text[!blank]

    tibble::tibble(
      column = column,
      present = TRUE,
      class = paste(class(x), collapse = "/"),
      rows = length(x),
      missing_or_blank = sum(blank),
      distinct_nonblank = length(unique(populated)),
      indexed_cells = sum(
        grepl("\\[[0-9]+\\]", populated, perl = TRUE)
      ),
      max_characters = if (length(populated)) {
        max(nchar(populated))
      } else {
        0L
      }
    )
  })

  dplyr::bind_rows(rows)
}


# Inspect one deliberately selected coded field.
# Do not use this to print comments, identifiers, or other sensitive fields.
inspect_code_values <- function(data, column) {
  validate_data_frame(data)

  if (!is_one_string(column) || !column %in% names(data)) {
    stop(
      "`column` must name an existing column.",
      call. = FALSE
    )
  }

  x <- data[[column]]

  if (!is.atomic(x) || !is.null(dim(x))) {
    stop(
      "The selected column must be an atomic vector.",
      call. = FALSE
    )
  }

  value <- trimws(as.character(x))
  value[!is.na(value) & value == ""] <- NA_character_

  tibble::tibble(value = value) |>
    dplyr::count(value, name = "records", sort = TRUE)
}

input_inventory <- inspect_measles_inputs(df)
print(input_inventory, n = Inf)

inspect_code_values(df, "Patient_Hospitalized")
inspect_code_values(df, "Vaccinated___Received_measles")
inspect_code_values(df, "Part_of_an_outbreak")
inspect_code_values(df, "Imported_")
inspect_code_values(df, "Number_doses_received_ON_or_A")
inspect_code_values(df, "Age_Units")