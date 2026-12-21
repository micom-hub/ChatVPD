# These functions interact with ollama to list, download, check, or delete ollama models

# Return a list of installed models available in Ollama
ollama_model_list <- function(config = ollama_config()) {
  config <- validate_config(config)

  response <- ollama_api_request(
    path = "/api/tags",
    method = "GET",
    config = config
  )

  body <- ollama_api_json(response, simplify = FALSE)

  if (
    !is.list(body) ||
      !"models" %in% names(body) ||
      !is.list(body$models)
  ) {
    stop(
      "The local Ollama API returned an invalid model list.",
      call. = FALSE
    )
  }

  empty_result <- data.frame(
    name = character(),
    digest = character(),
    size_display = character(),
    modified_at = character(),
    stringsAsFactors = FALSE
  )

  if (length(body$models) == 0L) {
    return(empty_result)
  }

  rows <- lapply(body$models, function(model) {
    if (!is.list(model) || !is_one_string(model$name)) {
      stop(
        "The model list contains an invalid model entry.",
        call. = FALSE
      )
    }

    optional_text <- function(x) {
      if (is.null(x)) {
        return(NA_character_)
      }

      if (!is.character(x) || length(x) != 1L) {
        stop(
          "The model list contains an invalid metadata field.",
          call. = FALSE
        )
      }

      x
    }

    size <- model$size

    if (is.null(size)) {
      size <- NA_real_
    } else if (
      !is.numeric(size) ||
        length(size) != 1L ||
        is.na(size) ||
        !is.finite(size) ||
        size < 0
    ) {
      stop(
        "The model list contains an invalid model size.",
        call. = FALSE
      )
    }

    data.frame(
      name = model$name,
      digest = optional_text(model$digest),
      size_display = format_bytes(size),
      modified_at = optional_text(model$modified_at),
      stringsAsFactors = FALSE
    )
  })

  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result
}


# Check if a model name is within a model list
ollama_model_installed <- function(
  model,
  config = ollama_config()
) {
  model <- validate_model_name(model)
  models <- ollama_model_list(config)

  if (nrow(models) == 0L) {
    return(FALSE)
  }

  model %in% models$name
}

# Equivalent of ollamaR "pull" to download an ollama model
ollama_model_pull <- function(
  model,
  config = ollama_config(),
  confirm_download = FALSE
) {
  # validate inputs
  config <- validate_config(config)
  model <- validate_model_name(model)

  # check confirm
  if (isTRUE(confirm_download)) {
    stop(
      paste0(
        "Downloading a model requires internet access and may use ",
        "several gigabytes of disk space. Run the function again with ",
        "`confirm_download = TRUE` to proceed."
      ),
      call. = FALSE
    )
  }

  # check that we have ollama running
  status <- ollama_status(config)

  # if not reachable, prompt to start it up
  if (!status$reachable) {
    stop(
      paste0(
        "The local Ollama service is not reachable. ",
        "Run `ollama_start()` first."
      ),
      call. = FALSE
    )
  }

  # check if it's already installed and quit out
  if (ollama_model_installed(model, config)) {
    message(
      "The model is already installed: ",
      model
    )

    return(invisible(TRUE))
  }

  # begin download process -------
  message("Downloading model: ", model)
  message(
    paste0(
      "This can take several minutes. You will be notified when the process completes"
    )
  )

  # post a pull request
  response <- ollama_api_request(
    path = "/api/pull",
    method = "POST",
    body = list(
      model = model,
      stream = FALSE
    ),
    config = config,
    timeout = config$download_timeout
  )

  # Responds with status updates and a current status message
  result <- ollama_api_json(
    response,
    simplify = FALSE
  )

  if (!ollama_model_installed(model, config)) {
    warning(
      paste0(
        "Ollama completed the request, but the exact model name was ",
        "not found in the installed-model list."
      ),
      call. = FALSE
    )
  } else {
    message("Model download completed: ", model)
  }

  invisible(result)
}

ollama_model_remove <- function(
  model,
  config = ollama_config(),
  confirm_removal = FALSE
) {
  config <- validate_config(config)
  model <- validate_model_name(model)

  if (!isTRUE(confirm_removal)) {
    stop(
      "Model removal is permanent. Run again with ",
      "`confirm_removal = TRUE` to proceed.",
      call. = FALSE
    )
  }

  if (!ollama_model_installed(model, config)) {
    message("The model is not installed: ", model)
    return(invisible(FALSE))
  }

  response <- ollama_api_request(
    path = "/api/delete",
    method = "DELETE",
    body = list(model = model),
    config = config
  )

  # Some successful deletion responses have no body.
  if (nzchar(trimws(httr2::resp_body_string(response)))) {
    ollama_api_json(response, simplify = FALSE)
  }

  message("Removed model: ", model)
  invisible(TRUE)
}
