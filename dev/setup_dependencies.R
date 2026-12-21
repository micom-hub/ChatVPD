# dev/setup_dependencies.R
#
# Explicit development setup.
# Source this file when preparing a new R environment.
#
# Installing packages requires internet access.
# Packages are not attached to the search path.

#@TODO CH replace this with a renv lock once we've settled on dependencies

local({
  required_packages <- c(
    # Local structured LLM interface
    "ellmer",

    # Ollama HTTP and process management
    "httr2",
    "processx",

    # Deterministic source processing and column selection
    "tibble",
    "dplyr",
    "purrr",
    "tidyselect",
    "rlang",

    # JSON payloads and serialization
    "jsonlite"
  )

  available <- vapply(
    required_packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )

  missing_packages <- required_packages[!available]

  if (length(missing_packages) > 0L) {
    message(
      "Installing missing packages: ",
      paste(missing_packages, collapse = ", ")
    )

    utils::install.packages(
      missing_packages,
      repos = "https://cloud.r-project.org"
    )
  } else {
    message("All required packages are available.")
  }

  # Confirm that installation succeeded and namespaces can be loaded.
  available <- vapply(
    required_packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )

  unavailable_packages <- required_packages[!available]

  if (length(unavailable_packages) > 0L) {
    stop(
      "Required packages remain unavailable:\n  ",
      paste(unavailable_packages, collapse = "\n  "),
      "\nReview installation messages before loading the project.",
      call. = FALSE
    )
  }

  message("ChatVPD dependency setup is complete. No packages were attached.")
})