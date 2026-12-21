# Contains validation function helpers that return the input, and error if failed

# check that x is number + is positive
validate_positive_number <- function(x, argument_name) {
  valid <- is.numeric(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    is.finite(x) &&
    x > 0

  if (!valid) {
    stop(
      "`",
      argument_name,
      "` must be one positive number.",
      call. = FALSE
    )
  }

  x
}


# check that base_url is 'url-like'
validate_local_ollama_url <- function(base_url) {
  valid_character <- is.character(base_url) &&
    length(base_url) == 1L &&
    !is.na(base_url) &&
    nzchar(trimws(base_url))

  if (!valid_character) {
    stop(
      "`base_url` must be one nonempty character value.",
      call. = FALSE
    )
  }

  base_url <- trimws(base_url)

  # Remove trailing slashes so URLs are constructed consistently.
  base_url <- sub("/+$", "", base_url)

  # Only an explicit IPv4 or IPv6 loopback address is accepted.
  local_pattern <- paste0(
    "^http://",
    "(127\\.0\\.0\\.1|\\[::1\\])",
    ":([0-9]{1,5})$"
  )

  if (!grepl(local_pattern, base_url)) {
    stop(
      paste0(
        "Ollama must use an explicit local loopback address.\n",
        "Expected a URL such as http://127.0.0.1:11434.\n",
        "Received: ",
        base_url
      ),
      call. = FALSE
    )
  }

  # port constraints
  port_text <- sub("^.*:", "", base_url)
  port <- suppressWarnings(as.integer(port_text))

  if (is.na(port) || port < 1L || port > 65535L) {
    stop(
      "The Ollama URL contains an invalid port.",
      call. = FALSE
    )
  }

  base_url
}

# check that config is vpdllm_config class (therefore created with ollama_config())
validate_config <- function(config) {
  if (!is.list(config) || !inherits(config, "vpdllm_config")) {
    stop(
      "`config` must be created with `ollama_config()`.",
      call. = FALSE
    )
  }

  required <- c(
    "base_url",
    "request_timeout",
    "download_timeout"
  )

  missing_fields <- setdiff(required, names(config))

  if (length(missing_fields) > 0L) {
    stop(
      "`config` is missing: ",
      paste(missing_fields, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  config$base_url <- validate_local_ollama_url(config$base_url)

  config$request_timeout <- validate_positive_number(
    config$request_timeout,
    "request_timeout"
  )

  config$download_timeout <- validate_positive_number(
    config$download_timeout,
    "download_timeout"
  )

  config
}


# Validation helper to check if ollama was killed
validate_process_kill_result <- function(
  result,
  acceptable_statuses = c(0L, 1L),
  description = "process termination"
) {
  valid_status <- is.list(result) &&
    is.numeric(result$status) &&
    length(result$status) == 1L &&
    !is.na(result$status) &&
    is.finite(result$status) &&
    result$status == floor(result$status)

  if (!valid_status) {
    stop(
      "An invalid system-command result was provided.",
      call. = FALSE
    )
  }

  if (!result$status %in% acceptable_statuses) {
    output_text <- function(x) {
      if (is.null(x)) {
        return("")
      }

      x <- as.character(x)
      x <- x[!is.na(x)]
      trimws(paste(x, collapse = "\n"))
    }

    stderr <- output_text(result$stderr)
    stdout <- output_text(result$stdout)

    stop(
      "A problem occurred during ",
      description,
      ".\nExit status: ",
      result$status,
      if (nzchar(stderr)) paste0("\nError output:\n", stderr) else "",
      if (nzchar(stdout)) paste0("\nStandard output:\n", stdout) else "",
      call. = FALSE
    )
  }

  invisible(result)
}


# Helper func to validate a model name input
validate_model_name <- function(model) {
  if (
    !is.character(model) ||
      length(model) != 1L ||
      is.na(model) ||
      !nzchar(trimws(model))
  ) {
    stop("`model` must be one nonempty character value.", call. = FALSE)
  }

  model <- trimws(model)

  # Allow common Ollama model identifiers but reject whitespace and shell-like
  # characters. The model name is sent as JSON, not executed as a command.
  if (!grepl("^[A-Za-z0-9._:/-]+$", model)) {
    stop(
      "`model` contains unsupported characters.",
      call. = FALSE
    )
  }

  model
}

is_one_string <- function(x, allow_empty = FALSE) {
  valid <- is.character(x) &&
    length(x) == 1L &&
    !is.na(x)

  if (!allow_empty) {
    valid <- valid && nzchar(trimws(x))
  }

  valid
}


validate_data_frame <- function(data) {
  if (!is.data.frame(data)) {
    stop(
      "`data` must be a data frame or tibble.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}


validate_named_character <- function(x, argument_name) {
  valid <- is.character(x) &&
    length(x) > 0L &&
    !is.null(names(x)) &&
    !anyNA(x) &&
    !anyNA(names(x)) &&
    all(nzchar(trimws(x))) &&
    all(nzchar(trimws(names(x)))) &&
    !anyDuplicated(names(x))

  if (!valid) {
    stop(
      "`",
      argument_name,
      "` must be a named character vector with unique, ",
      "nonmissing, nonempty names and values.",
      call. = FALSE
    )
  }

  x
}

# Tidy selection helper
resolve_one_column <- function(
  data,
  column_quo,
  argument_name,
  optional = FALSE
) {
  validate_data_frame(data)

  if (rlang::quo_is_null(column_quo)) {
    if (isTRUE(optional)) {
      return(NULL)
    }

    stop(
      "`",
      argument_name,
      "` must identify one column.",
      call. = FALSE
    )
  }

  selected <- tidyselect::eval_select(
    expr = column_quo,
    data = data,
    error_call = rlang::caller_env()
  )

  if (length(selected) != 1L) {
    stop(
      "`",
      argument_name,
      "` must identify exactly one column.",
      call. = FALSE
    )
  }

  names(data)[[unname(selected[[1]])]]
}
