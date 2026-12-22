# dev/run_tests.R
#
# Runs all the testthat tests in summary mode

if (!requireNamespace("testthat", quietly = TRUE)) {
  stop(
    "Install development dependencies first:\n",
    "source('dev/setup_dependencies.R')",
    call. = FALSE
  )
}

if (!dir.exists("tests/testthat")) {
  stop(
    "Run this script from the ChatVPD repository root.",
    call. = FALSE
  )
}

# If true, runs ollama tests as well
Sys.setenv(CHATVPD_TEST_OLLAMA = "true")


testthat::test_dir(
  path = "tests/testthat",
  reporter = "summary"
)

# Can run this after to disable for future testing
Sys.unsetenv("CHATVPD_TEST_OLLAMA")
