# Helpers to run / mock testing
make_engine_plan <- function() {
  chatvpd_plan(
    inputs = list(
      comments = "The patient was admitted. School exposure suspected."
    ),
    extractions = c("hospital_notes", "transmission")
  )
}

# Mocked function
row_runner_with_request <- function(request) {
  runner <- chatvpd_run_row

  test_environment <- new.env(
    parent = environment(chatvpd_run_row)
  )

  test_environment$chatvpd <- request
  environment(runner) <- test_environment

  runner
}


testthat::test_that("combined instructions include both tasks", {
  plan <- make_engine_plan()

  prompt <- chatvpd_combined_prompt(
    plan$configs,
    plan$rows[[1]]$operations
  )

  testthat::expect_match(prompt, "EXTRACTION: hospital_notes", fixed = TRUE)
  testthat::expect_match(prompt, "EXTRACTION: transmission", fixed = TRUE)
  testthat::expect_match(prompt, "PERMITTED SOURCES: comments", fixed = TRUE)
})


testthat::test_that("evidence data frames normalize to object lists", {
  candidate <- chatvpd_normalize_candidate(list(
    value = "Admission documented.",
    evidence = data.frame(
      source = "comments",
      quote = "was admitted"
    )
  ))

  testthat::expect_identical(
    candidate$evidence,
    list(list(source = "comments", quote = "was admitted"))
  )

  missing <- chatvpd_normalize_candidate(list(
    value = "",
    evidence = list()
  ))

  testthat::expect_identical(missing$value, NA_character_)
})


testthat::test_that("one request handles two extractions independently", {
  plan <- make_engine_plan()
  calls <- 0L

  run_row <- row_runner_with_request(function(...) {
    calls <<- calls + 1L

    list(
      status = "success",
      output = list(
        hospital_notes = list(
          value = "Admission documented.",
          evidence = list(list(
            source = "comments",
            quote = "was admitted"
          ))
        ),
        transmission = list(
          value = "School exposure suspected.",
          evidence = list(list(
            source = "comments",
            quote = "Unsupported quotation"
          ))
        )
      ),
      error = NULL,
      model = "test-model",
      elapsed_seconds = 0.1,
      attempts = 1L
    )
  })

  result <- run_row(
    plan$rows[[1]],
    plan$configs,
    model = "test-model"
  )

  testthat::expect_identical(calls, 1L)
  testthat::expect_identical(result$request$attempts, 1L)
  testthat::expect_identical(result$status, "partial")

  testthat::expect_identical(
    result$extractions$hospital_notes$status,
    "success"
  )

  testthat::expect_identical(
    result$extractions$hospital_notes$value,
    "Admission documented."
  )

  testthat::expect_identical(
    result$extractions$transmission$status,
    "validation_error"
  )

  testthat::expect_identical(
    result$extractions$transmission$value,
    NA_character_
  )

  testthat::expect_false(
    is.null(result$extractions$transmission$candidate)
  )
})


testthat::test_that("rows without input make no request", {
  plan <- chatvpd_plan(
    inputs = list(comments = NA_character_),
    extractions = c("hospital_notes", "transmission")
  )

  run_row <- row_runner_with_request(function(...) {
    stop("A request should not occur.")
  })

  result <- run_row(
    plan$rows[[1]],
    plan$configs,
    model = "test-model"
  )

  testthat::expect_identical(result$status, "no_input")
  testthat::expect_identical(result$request$attempts, 0L)

  testthat::expect_identical(
    result$extractions$hospital_notes$status,
    "no_input"
  )

  testthat::expect_identical(
    result$extractions$transmission$status,
    "no_input"
  )
})


testthat::test_that("request failures remain explicit", {
  plan <- make_engine_plan()

  run_row <- row_runner_with_request(function(...) {
    list(
      status = "error",
      output = NULL,
      error = "Synthetic request failure.",
      model = "test-model",
      elapsed_seconds = 0.1,
      attempts = 1L
    )
  })

  result <- run_row(
    plan$rows[[1]],
    plan$configs,
    model = "test-model"
  )

  testthat::expect_identical(result$status, "error")
  testthat::expect_identical(result$request$attempts, 1L)

  for (name in c("hospital_notes", "transmission")) {
    testthat::expect_identical(
      result$extractions[[name]]$status,
      "error"
    )

    testthat::expect_identical(
      result$extractions[[name]]$value,
      NA_character_
    )

    testthat::expect_identical(
      result$extractions[[name]]$issues,
      "Synthetic request failure."
    )
  }
})


testthat::test_that("missing combined output keys are rejected", {
  plan <- make_engine_plan()

  run_row <- row_runner_with_request(function(...) {
    list(
      status = "success",
      output = list(
        hospital_notes = list(
          value = "",
          evidence = list()
        )
      ),
      error = NULL,
      model = "test-model",
      elapsed_seconds = 0.1,
      attempts = 1L
    )
  })

  result <- run_row(
    plan$rows[[1]],
    plan$configs,
    model = "test-model"
  )

  testthat::expect_identical(result$status, "validation_error")

  for (name in c("hospital_notes", "transmission")) {
    testthat::expect_identical(
      result$extractions[[name]]$status,
      "validation_error"
    )

    testthat::expect_identical(
      result$extractions[[name]]$value,
      NA_character_
    )

    testthat::expect_match(
      result$extractions[[name]]$issues,
      "Combined output"
    )
  }
})
