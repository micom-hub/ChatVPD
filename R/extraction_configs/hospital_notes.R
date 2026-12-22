# R/extraction_configs/hospital_notes.R

hospital_notes_config <- function() {
  list(
    name = "hospital_notes",

    inputs = c(
      "comments",
      "hospitalized",
      "pneumonia",
      "thrombocytopenia",
      "other_complications",
      "other_complication_details"
    ),

    instructions = paste(
      "Extract a concise hospitalization and complication summary.",
      "Use only the sources assigned to this extraction.",
      "Include explicitly documented hospitalization details and complications.",
      "Do not infer hospitalization from the presence or severity of a complication.",
      "Do not interpret unrecognized coded values using assumed code mappings.",
      "Preserve explicit uncertainty and unresolved conflicting statements.",
      "Do not include unrelated information from the comments.",
      "If no interpretable relevant information is present, return no value.",
      "Every populated value must have exact supporting source quotations.",
      sep = "\n"
    ),

    output = list(
      value_type = "text",
      evidence_required = TRUE
    ),

    # Inputs have already undergone shared scalar preparation.
    # A branch-specific transformation can replace this later.
    prepare = identity,

    validate = chatvpd_validate_text_output
  )
}