# Tests things that could be encountered within source data, and that they're correctly normalized

# Date testing ------

testthat::test_that("complete dates normalize to ISO text", {
  testthat::expect_identical(
    parse_source_date("12/18/2026"),
    "2026-12-18"
  )

  testthat::expect_identical(
    parse_source_date("1/2/2026"),
    "2026-01-02"
  )

  testthat::expect_identical(
    parse_source_date("2026-12-18"),
    "2026-12-18"
  )

  testthat::expect_identical(
    parse_source_date(as.Date("2026-12-18")),
    "2026-12-18"
  )

  testthat::expect_identical(
    parse_source_date(" 2026-12-18 "),
    "2026-12-18"
  )
})

testthat::test_that("calendar validation handles leap years", {
  testthat::expect_identical(
    parse_source_date("02/29/2024"),
    "2024-02-29"
  )

  testthat::expect_identical(
    parse_source_date("02/29/2026"),
    NA_character_
  )

  testthat::expect_identical(
    parse_source_date("04/31/2026"),
    NA_character_
  )
})

testthat::test_that("unsupported date expressions remain unresolved", {
  unsupported <- c(
    "12/18/26",
    "12/2026",
    "2026",
    "yesterday",
    "2026-12-18 10:30:00",
    "12/18/2026 additional text",
    "2026-13-01",
    "2026-00-01",
    "2026-01-00"
  )

  for (value in unsupported) {
    testthat::expect_identical(
      parse_source_date(value),
      NA_character_,
      info = paste("Input:", value)
    )
  }
})

testthat::test_that("missing dates and invalid scalar inputs are handled", {
  testthat::expect_identical(
    parse_source_date(NULL),
    NA_character_
  )

  testthat::expect_identical(
    parse_source_date(""),
    NA_character_
  )

  testthat::expect_identical(
    parse_source_date(NA_character_),
    NA_character_
  )

  testthat::expect_error(
    parse_source_date(c("2026-01-01", "2026-01-02")),
    "one atomic"
  )
})


# Index parsing and alignment testing ------
testthat::test_that("indexed parsing preserves explicit source indexes", {
  parsed <- parse_indexed_values(
    "[2]Clinic B[0]Clinic A[5]Clinic C"
  )

  testthat::expect_identical(
    parsed$source_index,
    c(2L, 0L, 5L)
  )

  testthat::expect_identical(
    parsed$value,
    c("Clinic B", "Clinic A", "Clinic C")
  )

  testthat::expect_true(all(parsed$was_indexed))
})

testthat::test_that("blank indexed entries do not shift other indexes", {
  parsed <- parse_indexed_values("[0][2]MMR[5]")

  testthat::expect_identical(parsed$source_index, 2L)
  testthat::expect_identical(parsed$value, "MMR")
})

testthat::test_that("duplicate indexes and leading content are rejected", {
  testthat::expect_error(
    parse_indexed_values("[0]MMR[0]MMR"),
    "duplicated"
  )

  testthat::expect_error(
    parse_indexed_values("unassigned text[0]MMR"),
    "before the first"
  )

  testthat::expect_error(
    parse_indexed_values("[999999999999]MMR"),
    "integer range"
  )
})

testthat::test_that("literal code-like text is preserved", {
  parsed <- parse_indexed_values("[0]NONE[1]UNKNOWN")

  testthat::expect_identical(
    parsed$value,
    c("NONE", "UNKNOWN")
  )
})

testthat::test_that("parallel indexed fields align without position matching", {
  result <- align_indexed_fields(list(
    vaccine = "[0]MMR[2]MMR",
    date_text = "[2]12/18/2026",
    clinic = "[0]Clinic A[2]Clinic B"
  ))

  testthat::expect_identical(
    result,
    list(
      list(
        source_index = 0L,
        vaccine = "MMR",
        clinic = "Clinic A"
      ),
      list(
        source_index = 2L,
        vaccine = "MMR",
        date_text = "12/18/2026",
        clinic = "Clinic B"
      )
    )
  )
})

testthat::test_that("unindexed fields form one scalar group", {
  result <- align_indexed_fields(list(
    vaccine = "MMR",
    clinic = "Clinic A",
    date_text = NA_character_
  ))

  testthat::expect_identical(
    result,
    list(list(
      source_index = 0L,
      vaccine = "MMR",
      clinic = "Clinic A"
    ))
  )
})

testthat::test_that("mixed populated structures are rejected", {
  testthat::expect_error(
    align_indexed_fields(list(
      vaccine = "[0]MMR",
      clinic = "Clinic A"
    )),
    "mix indexed and unindexed"
  )

  # A missing role does not create a structure mismatch.
  testthat::expect_no_error(
    align_indexed_fields(list(
      vaccine = "[0]MMR",
      clinic = NA_character_
    ))
  )
})

testthat::test_that("empty inputs and invalid role names are handled", {
  testthat::expect_identical(
    align_indexed_fields(list(
      vaccine = NA_character_,
      clinic = ""
    )),
    list()
  )

  testthat::expect_error(
    align_indexed_fields(list("MMR")),
    "named list"
  )

  testthat::expect_error(
    align_indexed_fields(list(source_index = "MMR")),
    "reserved"
  )

  duplicated_roles <- stats::setNames(
    list("MMR", "Clinic A"),
    c("value", "value")
  )

  testthat::expect_error(
    align_indexed_fields(duplicated_roles),
    "unique"
  )
})
