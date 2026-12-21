# A bunch of basic checks for the first wave of testing implementation

# Test that the helper loaded correctly -----
testthat::test_that("core functions are available", {
  expected_functions <- c(
    "%||%",
    "validate_data_frame",
    "validate_local_ollama_url",
    "resolve_one_column",
    "normalize_text_value",
    "normalize_yes_no_unknown",
    "parse_source_date",
    "parse_indexed_values",
    "align_indexed_fields",
    "source_reference",
    "ollama_config",
    "ollama_status",
    "ollama_model_list",
    "system_check"
  )

  for (function_name in expected_functions) {
    testthat::expect_true(
      exists(function_name, mode = "function", inherits = TRUE),
      info = paste("Missing function:", function_name)
    )
  }
})

# Test that the helpers do what they do basically ----
testthat::test_that("null fallback preserves populated values", {
  testthat::expect_identical(NULL %||% "fallback", "fallback")
  testthat::expect_identical(character() %||% "fallback", "fallback")
  testthat::expect_identical("value" %||% "fallback", "value")

  # NA is a value, not NULL or an empty vector.
  testthat::expect_identical(NA_character_ %||% "fallback", NA_character_)
})

testthat::test_that("data-frame validation accepts supported inputs", {
  testthat::expect_no_error(
    validate_data_frame(data.frame(value = "example"))
  )

  testthat::expect_no_error(
    validate_data_frame(tibble::tibble(value = "example"))
  )

  testthat::expect_error(
    validate_data_frame(list(value = "example")),
    "data frame"
  )
})

testthat::test_that("default Ollama configuration is constructed", {
  config <- ollama_config()

  testthat::expect_type(config, "list")
  testthat::expect_identical(
    config$base_url,
    "http://127.0.0.1:11434"
  )
  testthat::expect_true(config$request_timeout > 0)
  testthat::expect_true(config$download_timeout > 0)
})
