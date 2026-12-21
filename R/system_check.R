# High level diagnostics check, this could be front facing

system_check <- function(
  config = ollama_config(),
  print_result = TRUE
) {
  config <- validate_config(config)

  if (
    !is.logical(print_result) ||
      length(print_result) != 1L ||
      is.na(print_result)
  ) {
    stop(
      "`print_result` must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  status <- ollama_status(config)
  models <- data.frame()
  model_error <- NULL

  if (status$reachable) {
    models <- tryCatch(
      ollama_model_list(config),
      error = function(error) {
        model_error <<- conditionMessage(error)
        data.frame()
      }
    )
  }

  result <- list(
    checked_at = Sys.time(),
    r_version = as.character(getRversion()),
    operating_system = Sys.info()[["sysname"]],
    architecture = Sys.info()[["machine"]],
    ollama_installed = status$installed,
    ollama_reachable = status$reachable,
    ollama_version = status$version,
    ollama_address = status$base_url,
    status_error = status$error,
    model_count = if (!is.null(model_error)) NA_integer_ else nrow(models),
    model_error = model_error,
    models = models,
    ready = status$reachable &&
      is.null(model_error) &&
      nrow(models) > 0L
  )

  if (print_result) {
    print(result)
  }

  invisible(result)
}

# prettier way to show results and try to provide user guidance
print.system_check <- function(x, ...) {
  # Print off the results diagnostics -----
  cat("Local LLM system check\n")
  cat("======================\n")
  cat("Checked at:       ", format(x$checked_at), "\n", sep = "")
  cat("R version:        ", x$r_version, "\n", sep = "")
  cat("Operating system: ", x$operating_system, "\n", sep = "")
  cat("Architecture:     ", x$architecture, "\n", sep = "")
  cat(
    "Ollama installed: ",
    if (x$ollama_installed) "yes" else "no",
    "\n",
    sep = ""
  )
  cat(
    "Ollama reachable: ",
    if (x$ollama_reachable) "yes" else "no",
    "\n",
    sep = ""
  )
  cat("Ollama address:   ", x$ollama_address, "\n", sep = "")
  cat("Installed models: ", x$model_count, "\n", sep = "")
  cat(
    "Ready for use:    ",
    if (x$ready) "yes" else "no",
    "\n",
    sep = ""
  )

  # indicates that install worked, but it can't run
  if (
    x$ollama_installed &&
      !x$ollama_reachable
  ) {
    cat("\nSuggested next step:\n")
    cat("  Run `ollama_start()`.\n")
  }

  if (!x$ollama_installed) {
    cat("\nSuggested next step:\n")
    cat("  Run `ollama_installation_help()`.\n")
  }

  # No models installed yet
  if (
    x$ollama_reachable &&
      x$model_count == 0L
  ) {
    cat("\nSuggested next step:\n")
    cat("  Install a model with `ollama_model_pull()`.\n")
  }

  # Just return installed models
  if (x$model_count > 0L) {
    cat("\nInstalled models:\n")
    print(x$models, row.names = FALSE)
  }

  invisible(x)
}
