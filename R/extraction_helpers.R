# R/extraction_helpers.R
#
# Shared extraction configuration and planning helpers.
# These functions don't call Ollama

# -------------------------------------------------------------------------
# Supported names and branch selection
# -------------------------------------------------------------------------

# These are the supported input options currently
chatvpd_input_names <- function() {
  c(
    "comments",
    "hospitalized",
    "pneumonia",
    "thrombocytopenia",
    "other_complications",
    "other_complication_details",
    "transmission_setting"
  )
}

# These are the supported extraction operations
chatvpd_extraction_names <- function() {
  c(
    "hospital_notes",
    "transmission"
  )
}


chatvpd_extraction_config <- function(extraction) {
  if (!is_one_string(extraction)) {
    stop(
      "`extraction` must be one supported extraction name.",
      call. = FALSE
    )
  }

  # Each branch can eventually define its own preparation,
  # output processing, and validation.
  switch(
    extraction,
    hospital_notes = hospital_notes_config(),
    transmission = transmission_config(),
    stop(
      "Unsupported extraction: ",
      extraction,
      ". Supported names: ",
      paste(chatvpd_extraction_names(), collapse = ", "),
      ".",
      call. = FALSE
    )
  )
}


# -------------------------------------------------------------------------
# Vectorized input validation
# -------------------------------------------------------------------------

chatvpd_validate_inputs <- function(inputs) {
  if (
    !is.list(inputs) ||
      is.data.frame(inputs) ||
      length(inputs) == 0L ||
      is.null(names(inputs)) ||
      anyNA(names(inputs)) ||
      any(!nzchar(trimws(names(inputs)))) ||
      anyDuplicated(names(inputs))
  ) {
    stop(
      "`inputs` must be a nonempty named list with unique input names.",
      call. = FALSE
    )
  }

  unsupported <- setdiff(names(inputs), chatvpd_input_names())

  if (length(unsupported) > 0L) {
    stop(
      "Unsupported input names: ",
      paste(unsupported, collapse = ", "),
      ". Use `chatvpd_input_names()` to see supported names.",
      call. = FALSE
    )
  }

  valid_vectors <- vapply(
    inputs,
    function(x) {
      !is.null(x) &&
        is.atomic(x) &&
        is.null(dim(x)) &&
        !is.raw(x) &&
        !is.complex(x)
    },
    logical(1)
  )

  if (!all(valid_vectors)) {
    stop(
      "Inputs must be atomic vectors, not NULL, matrices, or list-columns. ",
      "Invalid inputs: ",
      paste(names(inputs)[!valid_vectors], collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  input_lengths <- lengths(inputs)

  if (length(unique(input_lengths)) != 1L) {
    stop(
      "All input vectors must have equal lengths. ",
      "Implicit recycling is not supported.",
      call. = FALSE
    )
  }

  invisible(input_lengths[[1]])
}


# -------------------------------------------------------------------------
# Shared preparation and output validation
# -------------------------------------------------------------------------

chatvpd_prepare_sources <- function(sources) {
  # Sources are named scalar values for one row.
  # No field-specific code interpretation is performed here.
  lapply(sources, normalize_text_value)
}


chatvpd_validate_text_output <- function(output, sources) {
  # Minimal output config for the initial narrative extractions:
  #
  # value:
  #   character(1), or NA_character_ for no supported information
  #
  # evidence:
  #   list of objects containing source and quote
  #
  # Empty string is reserved for the model adapter to convert to NA.
  # This validator receives the R-side candidate.

  issues <- character()

  if (
    !is.list(output) ||
      is.data.frame(output) ||
      is.null(names(output)) ||
      anyDuplicated(names(output)) ||
      !setequal(names(output), c("value", "evidence"))
  ) {
    return(list(
      valid = FALSE,
      issues = "Output must contain exactly value and evidence."
    ))
  }

  value_valid <- is.character(output$value) &&
    length(output$value) == 1L

  if (!value_valid) {
    issues <- c(issues, "value must be a character scalar.")
  } else if (
    !is.na(output$value) &&
      !nzchar(trimws(output$value))
  ) {
    issues <- c(
      issues,
      "A missing value must be NA_character_, not blank text."
    )
  }

  evidence <- output$evidence

  if (!is.list(evidence) || is.data.frame(evidence)) {
    return(list(
      valid = FALSE,
      issues = c(issues, "evidence must be a list of evidence objects.")
    ))
  }

  for (item in evidence) {
    if (
      !is.list(item) ||
        is.data.frame(item) ||
        is.null(names(item)) ||
        anyDuplicated(names(item)) ||
        !setequal(names(item), c("source", "quote")) ||
        !is_one_string(item$source) ||
        !is_one_string(item$quote)
    ) {
      issues <- c(issues, "Invalid evidence object.")
      next
    }

    if (!item$source %in% names(sources)) {
      issues <- c(issues, "Evidence cites an unavailable source.")
      next
    }

    source_text <- sources[[item$source]]

    if (
      is.na(source_text) ||
        !grepl(item$quote, source_text, fixed = TRUE)
    ) {
      issues <- c(
        issues,
        "Evidence quote is not an exact substring of its source."
      )
    }
  }

  if (
    value_valid &&
      !is.na(output$value) &&
      length(evidence) == 0L
  ) {
    issues <- c(issues, "A populated value requires evidence.")
  }

  if (
    value_valid &&
      is.na(output$value) &&
      length(evidence) > 0L
  ) {
    issues <- c(
      issues,
      "A missing value must have an empty evidence list."
    )
  }

  list(
    valid = length(issues) == 0L,
    issues = unique(issues)
  )
}


# -------------------------------------------------------------------------
# Combined row-level planning
# -------------------------------------------------------------------------

chatvpd_plan <- function(inputs, extractions) {
  row_count <- chatvpd_validate_inputs(inputs)

  if (
    !is.character(extractions) ||
      length(extractions) == 0L ||
      anyNA(extractions) ||
      any(!nzchar(trimws(extractions))) ||
      anyDuplicated(extractions)
  ) {
    stop(
      "`extractions` must be a nonempty character vector ",
      "of unique supported extraction names.",
      call. = FALSE
    )
  }

  configs <- lapply(extractions, chatvpd_extraction_config)
  names(configs) <- extractions

  used_inputs <- unique(unlist(
    lapply(configs, function(x) x$inputs),
    use.names = FALSE
  ))

  unused_inputs <- setdiff(names(inputs), used_inputs)

  if (length(unused_inputs) > 0L) {
    stop(
      "Inputs are not used by the selected extractions: ",
      paste(unused_inputs, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  # Each initial configuration requires at least one of its source
  # roles to be supplied. Missing row values are handled separately.
  for (config in configs) {
    if (!any(config$inputs %in% names(inputs))) {
      stop(
        "Extraction `",
        config$name,
        "` requires at least one of: ",
        paste(config$inputs, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }

  rows <- lapply(seq_len(row_count), function(row_index) {
    raw_sources <- lapply(inputs, function(x) x[row_index])

    # Shared sources are prepared once and included once.
    sources <- chatvpd_prepare_sources(raw_sources)

    operations <- lapply(configs, function(config) {
      available_roles <- config$inputs[
        config$inputs %in% names(sources)
      ]

      operation_sources <- config$prepare(
        sources[available_roles]
      )

      has_input <- any(vapply(
        operation_sources,
        function(x) !is.na(x),
        logical(1)
      ))

      list(
        sources = available_roles,
        status = if (has_input) "pending" else "no_input"
      )
    })

    needs_request <- any(vapply(
      operations,
      function(x) identical(x$status, "pending"),
      logical(1)
    ))

    list(
      row_index = row_index,
      sources = sources,
      operations = operations,
      needs_request = needs_request
    )
  })

  list(
    row_count = row_count,
    configs = configs,
    rows = rows
  )
}


# -------------------------------------------------------------------------
# Per-row result template
# -------------------------------------------------------------------------

chatvpd_result_template <- function(row_plan) {
  extractions <- lapply(row_plan$operations, function(operation) {
    list(
      value = NA_character_,
      candidate = NULL,
      status = operation$status,
      evidence = list(),
      issues = character()
    )
  })

  list(
    row_index = row_plan$row_index,
    status = if (row_plan$needs_request) "pending" else "no_input",
    extractions = extractions,
    request = list(
      attempts = 0L,
      model = NA_character_,
      elapsed_seconds = NA_real_
    )
  )
}
