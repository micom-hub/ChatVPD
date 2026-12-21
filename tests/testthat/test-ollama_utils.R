# tests/testthat/test-ollama_utils.R
#
# Live Ollama integration tests.
#
# Enable from the repository root:
# Sys.setenv(CHATVPD_TEST_OLLAMA = "true")
# source("dev/run_tests.R")
#
# Disable afterward:
# Sys.unsetenv("CHATVPD_TEST_OLLAMA")

skip_unless_live_ollama <- function() {
  testthat::skip_if(
    Sys.getenv("CHATVPD_TEST_OLLAMA") != "true",
    "Live Ollama tests are disabled."
  )

  testthat::skip_if(
    !ollama_is_installed(),
    "Ollama is not installed."
  )
}

check_ollama_communication <- function(config) {
  # 1. Verify readiness and version metadata.
  status <- ollama_status(config)

  testthat::expect_true(status$reachable)
  testthat::expect_true(is_one_string(status$version))

  # 2. Exercise the API request and JSON parsing functions directly.
  response <- ollama_api_request(
    path = "/api/version",
    method = "GET",
    config = config
  )

  testthat::expect_identical(httr2::resp_status(response), 200L)

  body <- ollama_api_json(response)

  testthat::expect_type(body, "list")
  testthat::expect_true(is_one_string(body$version))

  # 3. Verify model listing. An empty installed-model list is valid.
  models <- ollama_model_list(config)

  testthat::expect_s3_class(models, "data.frame")
  testthat::expect_true(
    all(
      c(
        "name",
        "digest",
        "size_display",
        "modified_at"
      ) %in%
        names(models)
    )
  )

  if (nrow(models) > 0L) {
    testthat::expect_true(
      ollama_model_installed(models$name[[1]], config)
    )
  }

  # 4. Verify diagnostics without requiring installed models.
  diagnostics <- system_check(config, print_result = FALSE)

  testthat::expect_type(diagnostics, "list")
  testthat::expect_true(diagnostics$ollama_reachable)
  testthat::expect_null(diagnostics$model_error)
  testthat::expect_equal(diagnostics$model_count, nrow(models))

  invisible(TRUE)
}

testthat::test_that("an existing Ollama service supports communication", {
  skip_unless_live_ollama()

  config <- ollama_config()
  status <- ollama_status(config)

  testthat::skip_if(
    !status$reachable,
    "No existing service; communication is tested in the lifecycle test."
  )

  check_ollama_communication(config)

  # This test does not stop an existing service.
})

testthat::test_that("an R-owned Ollama process starts, communicates, and stops", {
  skip_unless_live_ollama()

  config <- ollama_config()

  testthat::skip_if(
    ollama_status(config)$reachable,
    "An existing service is running; leave it untouched."
  )

  tracked <- .ollama_process_state$process

  testthat::skip_if(
    !is.null(tracked),
    "An existing tracked process handle is present; leave it untouched."
  )

  # Use a function so on.exit() cleans up if an assertion or request fails.
  run_lifecycle <- function() {
    owned_process <- NULL

    on.exit(
      {
        if (!is.null(owned_process) && owned_process$is_alive()) {
          owned_process$kill()
          owned_process$wait(timeout = 5000)
        }

        if (
          !is.null(owned_process) &&
            !owned_process$is_alive() &&
            identical(.ollama_process_state$process, owned_process)
        ) {
          .ollama_process_state$process <- NULL
        }
      },
      add = TRUE
    )

    # 1. Start a service owned by this R session.
    started <- ollama_start(config, wait_seconds = 30)
    owned_process <- .ollama_process_state$process

    testthat::expect_true(started$reachable)
    testthat::expect_false(is.null(owned_process))

    if (is.null(owned_process)) {
      stop("No R-owned process was created; lifecycle test cannot continue.")
    }

    testthat::expect_true(owned_process$is_alive())

    # 2. Verify communication while it is running.
    check_ollama_communication(config)

    # 3. Starting again should reuse the running service.
    testthat::expect_message(
      started_again <- ollama_start(config),
      "already running"
    )

    testthat::expect_true(started_again$reachable)
    testthat::expect_identical(
      .ollama_process_state$process,
      owned_process
    )

    # 4. Stop and verify actual process termination.
    testthat::expect_message(
      stopped <- ollama_stop(),
      "was stopped"
    )

    testthat::expect_true(stopped)
    testthat::expect_false(owned_process$is_alive())
    testthat::expect_null(.ollama_process_state$process)

    # Allow a short interval for the endpoint to close.
    deadline <- Sys.time() + 5

    repeat {
      reachable <- ollama_status(config)$reachable

      if (!reachable || Sys.time() >= deadline) {
        break
      }

      Sys.sleep(0.2)
    }

    testthat::expect_false(reachable)

    # 5. Stopping again should be a harmless no-op.
    testthat::expect_message(
      stopped_again <- ollama_stop(),
      "No process was stopped"
    )

    testthat::expect_false(stopped_again)
  }

  run_lifecycle()
})
