# 1. Setup and import ------------------------------------------------------

source("dev/load_project.R")
library(tidyverse)

input_path <- "/Users/cameron/Library/CloudStorage/Dropbox-UniversityofMichigan/SPH-MICOM/PROJECTS/MISUPPORT/to_be_named_ollama_thing/20261217_measles_investigations.csv"


mdss_raw <- readr::read_csv(
  input_path,
  locale = readr::locale(encoding = "ISO-8859-1"), # Need ISO instead of UTF
)

# 2. Small analysis helpers -----------------------------------------------

text <- function(x) {
  vapply(x, normalize_text_value, character(1))
}

date <- function(x) {
  as.Date(vapply(x, parse_source_date, character(1)), format = "%Y-%m-%d")
}

indicator <- function(x, unknown = "UNK") {
  vapply(
    x,
    normalize_yes_no_unknown,
    character(1),
    yes_codes = "Y",
    no_codes = "N",
    unknown_codes = unknown
  )
}


# 3. Deterministic preparation --------------------------------------------

mdss <- mdss_raw |>
  mutate(
    investigation_id = text(InvestigationID),
    onset_date = date(Onset_Date),
    rash_date = date(If_yes__Rash_Onset_Date),
    referral_date = date(Referral_Date),
    dob = date(Date_of_Birth),

    hospitalized = indicator(Patient_Hospitalized),
    vaccinated = indicator(Vaccinated___Received_measles),
    pneumonia = indicator(Pneumonia_),
    thrombocytopenia = indicator(Thrombocytopenia_),
    other_complications = indicator(Other_Complications_),
    measles_testing = indicator(Was_laboratory_testing_for_Me),
    other_testing = indicator(Was_other_laboratory_testing_),
    outbreak = indicator(Part_of_an_outbreak, unknown = "U"),

    comments = text(Comments_or_Additional_Inform),
    complication_details = text(If_yes__please_specify_),
    transmission_setting = text(Transmission_Setting__Where_d),

    imported_code = text(Imported_),
    other_lab_result_code = text(If_yes__other_lab_result),
    doses_source = text(Number_doses_received_ON_or_A)
  )

stopifnot(
  !anyNA(mdss$investigation_id),
  !anyDuplicated(mdss$investigation_id),
  nrow(mdss) == nrow(mdss_raw)
)


# 4. Inspect extraction preparation ---------------------------------------

# Use source codes for this offline plan only.
# Their interpreted representation and eligibility will be finalized
# before model execution.
plan <- chatvpd_plan(
  inputs = list(
    comments = mdss$comments,
    hospitalized = mdss$Patient_Hospitalized,
    pneumonia = mdss$Pneumonia_,
    thrombocytopenia = mdss$Thrombocytopenia_,
    other_complications = mdss$Other_Complications_,
    other_complication_details = mdss$complication_details,
    transmission_setting = mdss$transmission_setting
  ),
  extractions = c("hospital_notes", "transmission")
)

# 5. Combined extraction — forthcoming ------------------------------------

# mdss <- mdss |>
#   mutate(
#     extraction = chatvpd_extract(
#       inputs = list(
#         comments = comments,
#         hospitalized = ...,       # Finalized source representation
#         pneumonia = ...,
#         thrombocytopenia = ...,
#         other_complications = ...,
#         other_complication_details = complication_details,
#         transmission_setting = transmission_setting
#       ),
#       extractions = c("hospital_notes", "transmission"),
#       model = "YOUR_INSTALLED_MODEL",
#       config = ollama_config()
#     )
#   )

# 6. Line list and export — forthcoming -----------------------------------

# Assemble mapped fields and accepted extraction values.
# Leave manual-add fields blank; omit Condition.
# Preserve review findings separately.
#
# readr::write_csv(measles_line_list, "APPROVED_OUTPUT_PATH.csv", na = "")
