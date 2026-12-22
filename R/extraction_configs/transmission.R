# R/extraction_configs/transmission.R

transmission_config <- function() {
  list(
    name = "transmission",

    # Standard inputs that this operation looks at
    inputs = c(
      "comments",
      "transmission_setting"
    ),
    # Prompt provided to the LLM
    instructions = paste(
      "Extract a concise summary of explicitly documented transmission",
      "settings or circumstances.",
      "Use only the sources assigned to this extraction.",
      "Distinguish documented facts from suspected or uncertain statements.",
      "A setting alone does not establish a confirmed transmission source.",
      "Do not infer causality, a transmission chain, or another person's identity.",
      "Do not interpret unrecognized coded values using assumed code mappings.",
      "Do not include unrelated information from the comments.",
      "If no interpretable relevant information is present, return no value.",
      "Every populated value must have exact supporting source quotations.",
      sep = "\n"
    ),
    # Structure of the output to give
    output = list(
      value_type = "text",
      evidence_required = TRUE
    ),
    # preparation steps
    prepare = identity,
    # validation steps
    validate = chatvpd_validate_text_output
  )
}
