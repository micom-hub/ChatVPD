here::i_am("R/utils.R")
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
run_system_command <- function(command, args = character()) {
  result <- processx::run(
    command = command,
    args = args,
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
format_bytes <- function(bytes) {
  if (length(bytes) != 1L || is.na(bytes)) {
    return(NA_character_)
  }

  units <- c("B", "KB", "MB", "GB", "TB")
  value <- as.numeric(bytes)
  unit_position <- 1L

  # divide it out, check if it makes sense yet, if not, divide it out again
  while (value >= 1024 && unit_position < length(units)) {
    value <- value / 1024
    unit_position <- unit_position + 1L
  }

  paste0(
    format(round(value, 1), trim = TRUE),
    " ",
    units[[unit_position]]
  )
}




