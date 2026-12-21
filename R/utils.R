# little helper functions to use internally

# replace x with alternative if x is null/empty
`%||%` <- function(x, alternative) {
  if (is.null(x) || length(x) == 0L) {
    alternative
  } else {
    x
  }
}

# Helper to run a system command with processx
run_system_command <- function(
  command,
  args = character(),
  timeout = 30
) {
  if (!is_one_string(command)) {
    stop(
      "`command` must be one nonempty character value.",
      call. = FALSE
    )
  }

  if (!is.character(args) || anyNA(args)) {
    stop(
      "`args` must be a character vector without missing values.",
      call. = FALSE
    )
  }

  timeout <- validate_positive_number(timeout, "timeout")

  result <- processx::run(
    command = command,
    args = args,
    timeout = timeout,
    error_on_status = FALSE,
    echo = FALSE
  )

  list(
    command = command,
    args = args,
    status = result$status,
    stdout = result$stdout,
    stderr = result$stderr
  )
}

# take a byte amount as an input and manipulate it through hierarchies
# Mostly for benchmarking
format_bytes <- function(bytes) {
  valid <- is.numeric(bytes) &&
    length(bytes) == 1L &&
    !is.na(bytes) &&
    is.finite(bytes) &&
    bytes >= 0

  if (!valid) {
    return(NA_character_)
  }

  units <- c("B", "KB", "MB", "GB", "TB")
  value <- as.numeric(bytes)
  position <- 1L

  while (value >= 1024 && position < length(units)) {
    value <- value / 1024
    position <- position + 1L
  }

  paste0(
    format(round(value, 1), trim = TRUE),
    " ",
    units[[position]]
  )
}




