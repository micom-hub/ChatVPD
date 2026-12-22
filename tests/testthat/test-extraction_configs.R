# Tests for extraction configurations
testthat::test_that("supported names resolve to extraction configurations", {
  testthat::expect_identical(
    chatvpd_extraction_names(),
    c("hospital_notes", "transmission")
  )

  for (name in chatvpd_extraction_names()) {
    config <- chatvpd_extraction_config(name)

    testthat::expect_identical(config$name, name)
    testthat::expect_true(all(config$inputs %in% chatvpd_input_names()))
    testthat::expect_true(is.function(config$prepare))
    testthat::expect_true(is.function(config$validate))
  }

  testthat::expect_error(
    chatvpd_extraction_config("unsupported"),
    "Unsupported extraction"
  )
})


testthat::test_that("vector inputs cannot be silently recycled", {
  testthat::expect_error(
    chatvpd_plan(
      inputs = list(
        comments = c("First", "Second"),
        hospitalized = "Yes"
      ),
      extractions = "hospital_notes"
    ),
    "equal lengths"
  )
})


testthat::test_that("unknown and unused input roles are rejected", {
  testthat::expect_error(
    chatvpd_plan(
      inputs = list(comment_typo = "Text"),
      extractions = "hospital_notes"
    ),
    "Unsupported input"
  )

  testthat::expect_error(
    chatvpd_plan(
      inputs = list(
        comments = "Text",
        transmission_setting = "School"
      ),
      extractions = "hospital_notes"
    ),
    "not used"
  )
})


testthat::test_that("two extractions share one row-level source representation", {
  plan <- chatvpd_plan(
    inputs = list(
      comments = c(
        "Admitted to hospital. School exposure suspected.",
        NA_character_
      ),
      hospitalized = c("Yes", NA_character_),
      transmission_setting = c("School", NA_character_)
    ),
    extractions = c("hospital_notes", "transmission")
  )

  testthat::expect_identical(plan$row_count, 2L)
  testthat::expect_length(plan$rows, 2L)

  first <- plan$rows[[1]]

  testthat::expect_identical(
    names(first$sources),
    c("comments", "hospitalized", "transmission_setting")
  )

  testthat::expect_true(first$needs_request)
  testthat::expect_identical(
    names(first$operations),
    c("hospital_notes", "transmission")
  )

  testthat::expect_false(
    "transmission_setting" %in%
      first$operations$hospital_notes$sources
  )

  testthat::expect_false(plan$rows[[2]]$needs_request)
})


testthat::test_that("zero-row inputs produce no row plans", {
  plan <- chatvpd_plan(
    inputs = list(comments = character()),
    extractions = c("hospital_notes", "transmission")
  )

  testthat::expect_identical(plan$row_count, 0L)
  testthat::expect_length(plan$rows, 0L)
})


testthat::test_that("result templates preserve extraction-level missingness", {
  plan <- chatvpd_plan(
    inputs = list(
      hospitalized = "Yes",
      transmission_setting = NA_character_
    ),
    extractions = c("hospital_notes", "transmission")
  )

  result <- chatvpd_result_template(plan$rows[[1]])

  testthat::expect_identical(result$status, "pending")

  testthat::expect_identical(
    result$extractions$hospital_notes$status,
    "pending"
  )

  testthat::expect_identical(
    result$extractions$transmission$status,
    "no_input"
  )

  testthat::expect_identical(result$request$attempts, 0L)
})


testthat::test_that("populated narrative outputs require exact evidence", {
  sources <- list(
    comments = "The patient was admitted to hospital."
  )

  config <- hospital_notes_config()

  supported <- list(
    value = "Hospital admission documented.",
    evidence = list(list(
      source = "comments",
      quote = "was admitted to hospital"
    ))
  )

  testthat::expect_true(
    config$validate(supported, sources)$valid
  )

  unsupported <- supported
  unsupported$evidence[[1]]$quote <- "Discharged after five days"

  testthat::expect_false(
    config$validate(unsupported, sources)$valid
  )

  unsupported_source <- supported
  unsupported_source$evidence[[1]]$source <- "other_field"

  testthat::expect_false(
    config$validate(unsupported_source, sources)$valid
  )

  missing_evidence <- list(
    value = "Hospital admission documented.",
    evidence = list()
  )

  testthat::expect_false(
    config$validate(missing_evidence, sources)$valid
  )

  no_information <- list(
    value = NA_character_,
    evidence = list()
  )

  testthat::expect_true(
    config$validate(no_information, sources)$valid
  )
})
