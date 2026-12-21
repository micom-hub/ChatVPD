# This file contains the code to communicate with Ollama
# ollama_api_request() will be wrapped up in future code

# validate a path, fetch a config, and combine them to make an api url
ollama_api_url <- function(
  path,
  config = ollama_config()
) {
  config <- validate_config(config)

  if (!is_one_string(path)) {
    stop(
      "`path` must be one nonempty character value.",
      call. = FALSE
    )
  }

  path <- trimws(path)

  if (!startsWith(path, "/")) {
    path <- paste0("/", path)
  }

  if (!grepl("^/api/[A-Za-z0-9_/-]+$", path)) {
    stop(
      "`path` must identify an Ollama API endpoint, such as /api/tags.",
      call. = FALSE
    )
  }

  paste0(config$base_url, path)
}

ollama_api_request <- function(
  path,
  method = c("GET", "POST", "DELETE"),
  body = NULL,
  config = ollama_config(),
  timeout = NULL
) {
  config <- validate_config(config)
  method <- match.arg(method)

  if (is.null(timeout)) {
    timeout <- config$request_timeout
  }

  timeout <- validate_positive_number(timeout, "timeout")

  request <- httr2::request(ollama_api_url(path, config))
  request <- httr2::req_method(request, method)
  request <- httr2::req_timeout(request, seconds = timeout)

  request <- httr2::req_options(
    request,
    proxy = "",
    followlocation = FALSE
  )

  if (!is.null(body)) {
    request <- httr2::req_body_json(
      request,
      data = body,
      auto_unbox = TRUE
    )
  }

  request <- httr2::req_error(
    request,
    is_error = function(response) FALSE
  )

  response <- httr2::req_perform(request)
  status <- httr2::resp_status(response)

  if (status < 200L || status >= 300L) {
    stop(
      "The local Ollama API returned HTTP status ",
      status,
      ".",
      call. = FALSE
    )
  }

  response
}

ollama_api_json <- function(response, simplify = FALSE) {
  body <- httr2::resp_body_json(
    response,
    simplifyVector = simplify
  )

  if (is.list(body) && "error" %in% names(body)) {
    stop(
      "The local Ollama API returned an error payload.",
      call. = FALSE
    )
  }

  body
}
