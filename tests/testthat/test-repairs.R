# tests/testthat/test-repairs.R

testthat::test_that("scalar normalization does not truncate vectors", {
  testthat::expect_error(
    normalize_text_value(c("first", "second")),
    "one atomic"
  )

  testthat::expect_identical(normalize_text_value(" NONE "), "NONE")
  testthat::expect_identical(normalize_text_value("NA"), "NA")
  testthat::expect_identical(normalize_text_value(NA_character_), NA_character_)
})

testthat::test_that("code mappings are explicit and nonoverlapping", {
  testthat::expect_identical(
    normalize_yes_no_unknown("Yes"),
    "unrecognized"
  )

  testthat::expect_identical(
    normalize_yes_no_unknown("Yes", yes_codes = "YES"),
    "yes"
  )

  testthat::expect_error(
    normalize_yes_no_unknown(
      "Yes",
      yes_codes = "Yes",
      no_codes = "YES"
    ),
    "overlap"
  )
})

testthat::test_that("modified configuration is validated", {
  config <- ollama_config()
  config$request_timeout <- -1

  testthat::expect_error(validate_config(config), "positive")
})

testthat::test_that("row access rejects multiple rows", {
  testthat::expect_error(
    row_value(data.frame(value = c("a", "b")), "value"),
    "exactly one row"
  )
})

testthat::test_that("indexed prefixes are not silently discarded", {
  testthat::expect_error(
    parse_indexed_values("prefix[0]Clinic A"),
    "before the first"
  )
})

testthat::test_that("source indexes cannot be silently truncated", {
  testthat::expect_error(
    source_reference("Vaccine", "MMR", source_index = 1.5),
    "whole number"
  )
})

testthat::test_that("compaction preserves missing values and array positions", {
  object <- compact_nulls(list(
    absent = NULL,
    missing = NA_character_,
    empty = list()
  ))

  testthat::expect_false("absent" %in% names(object))
  testthat::expect_identical(object$missing, NA_character_)
  testthat::expect_identical(object$empty, list())

  testthat::expect_identical(
    compact_nulls(list(NULL, "value")),
    list(NULL, "value")
  )
})

testthat::test_that("invalid byte values are handled consistently", {
  testthat::expect_identical(format_bytes(Inf), NA_character_)
  testthat::expect_identical(format_bytes(-1), NA_character_)
  testthat::expect_identical(format_bytes("1024"), NA_character_)
  testthat::expect_identical(format_bytes(1024), "1 KB")
})
