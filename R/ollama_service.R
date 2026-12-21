# This file manages interactions with the Ollama app
#
# We create an environment to store info about the Ollama process started by the R session, but not to store narratives, prompts, or responses

# Set the ollama process environemnt and start it null -----
if (!exists(".ollama_process_state", inherits = FALSE)) {
  .ollama_process_state <- new.env(parent = emptyenv())
  .ollama_process_state$process <- NULL
  .ollama_process_state$stdout_file <- NULL
  .ollama_process_state$stderr_file <- NULL
}

# Functions to check Ollama status -------
# Check the status of a config object
ollama_status <- function(config = ollama_config()) {
  config <- validate_config(config)

  executable <- ollama_executable()
  reachable <- FALSE
  version <- NA_character_
  error_message <- NULL

  tryCatch(
    {
      response <- ollama_api_request(
        path = "/api/version",
        method = "GET",
        config = config,
        timeout = min(2, config$request_timeout)
      )

      body <- ollama_api_json(response, simplify = FALSE)

      if (!is.list(body) || !is_one_string(body$version)) {
        stop(
          "The local endpoint returned invalid Ollama version metadata.",
          call. = FALSE
        )
      }

      reachable <- TRUE
      version <- body$version
    },
    error = function(error) {
      error_message <<- conditionMessage(error)
    }
  )

  result <- list(
    installed = nzchar(executable),
    executable = if (nzchar(executable)) executable else NA_character_,
    reachable = reachable,
    base_url = config$base_url,
    version = version,
    error = error_message
  )

  class(result) <- "ollama_status"
  result
}

# Helper to extract list and print it nicely
# print.ollama_status(ollama_status())
print.ollama_status <- function(x, ...) {
  cat("Local Ollama status\n")
  cat("-------------------\n")
  cat(
    "Executable found: ",
    if (x$installed) "yes" else "no",
    "\n",
    sep = ""
  )
  cat(
    "API reachable:    ",
    if (x$reachable) "yes" else "no",
    "\n",
    sep = ""
  )
  cat("API address:      ", x$base_url, "\n", sep = "")

  if (!is.na(x$version)) {
    cat("Ollama version:   ", x$version, "\n", sep = "")
  }

  if (!is.null(x$error) && !x$reachable) {
    cat("Status detail:    ", x$error, "\n", sep = "")
  }

  invisible(x)
}

# Functions to start/stop Ollama -----
ollama_start <- function(
  config = ollama_config(),
  wait_seconds = 20
) {
  config <- validate_config(config)
  wait_seconds <- validate_positive_number(wait_seconds, "wait_seconds")

  status <- ollama_status(config)

  if (status$reachable) {
    message("Ollama is already running.")
    return(invisible(status))
  }

  executable <- ollama_executable()

  if (!nzchar(executable)) {
    stop(
      "The Ollama executable could not be found. ",
      "Run `ollama_installation_help()` for guidance.",
      call. = FALSE
    )
  }

  existing <- .ollama_process_state$process

  if (!is.null(existing) && existing$is_alive()) {
    stop(
      "This R session already owns an Ollama process, ",
      "but its API is not responding. Inspect its logs or stop it first.",
      call. = FALSE
    )
  }

  process_environment <- Sys.getenv()
  process_environment[["OLLAMA_HOST"]] <- sub(
    "^http://",
    "",
    config$base_url
  )

  home_directory <- Sys.getenv("HOME", unset = "")

  if (!nzchar(home_directory)) {
    home_directory <- path.expand("~")
  }

  if (!nzchar(home_directory) || !dir.exists(home_directory)) {
    stop(
      "An existing home directory is required to start Ollama.",
      call. = FALSE
    )
  }

  process_environment[["HOME"]] <- home_directory

  stdout_file <- tempfile("ollama-stdout-", fileext = ".log")
  stderr_file <- tempfile("ollama-stderr-", fileext = ".log")

  process <- processx::process$new(
    command = executable,
    args = "serve",
    stdout = stdout_file,
    stderr = stderr_file,
    cleanup = TRUE,
    env = process_environment
  )

  .ollama_process_state$process <- process
  .ollama_process_state$stdout_file <- stdout_file
  .ollama_process_state$stderr_file <- stderr_file

  ready <- FALSE

  on.exit(
    {
      if (!ready) {
        cleanup_error <- tryCatch(
          {
            if (process$is_alive()) {
              process$kill()
              process$wait(timeout = 5000)
            }

            if (process$is_alive()) {
              stop("The process is still running.")
            }

            NULL
          },
          error = function(error) conditionMessage(error)
        )

        if (is.null(cleanup_error)) {
          .ollama_process_state$process <- NULL
        } else {
          warning(
            "Startup failed and process cleanup was unsuccessful. ",
            "The process handle was retained; inspect `ollama_log_files()`.",
            call. = FALSE
          )
        }
      }
    },
    add = TRUE
  )

  deadline <- Sys.time() + wait_seconds

  repeat {
    if (!process$is_alive()) {
      stop(
        "Ollama stopped before becoming ready. ",
        "Use `ollama_log_files()` to locate its logs.",
        call. = FALSE
      )
    }

    status <- ollama_status(config)

    if (status$reachable && process$is_alive()) {
      ready <- TRUE
      message("The local Ollama service is ready.")
      return(invisible(status))
    }

    if (Sys.time() >= deadline) {
      stop(
        "Ollama did not become ready within ",
        wait_seconds,
        " seconds. Use `ollama_log_files()` to locate its logs.",
        call. = FALSE
      )
    }

    Sys.sleep(0.25)
  }
}

# Helper to stop an ollama process
# It will also die if the R session exits
ollama_stop <- function() {
  process <- .ollama_process_state$process

  if (is.null(process)) {
    message(
      "This R session did not start an Ollama process. ",
      "No process was stopped."
    )
    return(invisible(FALSE))
  }

  if (process$is_alive()) {
    process$kill()
    process$wait(timeout = 5000)
  }

  if (process$is_alive()) {
    stop(
      "The Ollama process could not be stopped. ",
      "Its process handle has been retained.",
      call. = FALSE
    )
  }

  .ollama_process_state$process <- NULL

  message("The Ollama process started by this R session was stopped.")
  invisible(TRUE)
}

# Sometimes there may be an existing ollama process in the background that prevents the R session from tracking the process. In these cases, kill the process and restart it
ollama_restart <- function(
  config = ollama_config(),
  confirm = FALSE,
  stop_wait_seconds = 10,
  start_wait_seconds = 20
) {
  # Validate inputs
  config <- validate_config(config)

  stop_wait_seconds <- validate_positive_number(
    stop_wait_seconds,
    "stop_wait_seconds"
  )

  start_wait_seconds <- validate_positive_number(
    start_wait_seconds,
    "start_wait_seconds"
  )

  # Check confirm
  if (!isTRUE(confirm)) {
    stop(
      paste0(
        "`ollama_restart()` will terminate all accessible Ollama processes, ",
        "including processes not started by this R session. This may ",
        "interrupt another program or R session.\n",
        "Run the function again with `confirm = TRUE` to continue."
      ),
      call. = FALSE
    )
  }

  message("Restarting the local Ollama service...")

  # kill the process
  ollama_force_stop(
    config = config,
    confirm = TRUE,
    wait_seconds = stop_wait_seconds
  )

  # remove stale process
  .ollama_process_state$process <- NULL

  # start over
  status <- ollama_start(
    config = config,
    wait_seconds = start_wait_seconds
  )

  if (!status$reachable) {
    stop(
      "Ollama was started, but its local API is not reachable.",
      call. = FALSE
    )
  }

  message("Ollama restarted successfully.")

  return(invisible(status))
}


# Helper to forcibly kill an ollama process, regardless of if this R session started it. Useful if running in the background, use with caution. User won't interface directly
ollama_force_stop <- function(
  config = ollama_config(),
  confirm = FALSE,
  wait_seconds = 10
) {
  config <- validate_config(config)

  wait_seconds <- validate_positive_number(
    wait_seconds,
    "wait_seconds"
  )

  if (!isTRUE(confirm)) {
    stop(
      paste0(
        "This function stops Ollama processes even when they were not ",
        "started by the current R session. This may interrupt other users, ",
        "applications, or R sessions using Ollama.\n",
        "Run the function again with `confirm = TRUE` to continue."
      ),
      call. = FALSE
    )
  }
  operating_system <- Sys.info()[["sysname"]]

  message("Attempting to stop all accessible Ollama processes...")

  # First handle any we are currently tracking
  tracked_process <- .ollama_process_state$process

  if (!is.null(tracked_process)) {
    tryCatch(
      {
        if (tracked_process$is_alive()) {
          tracked_process$kill()
          tracked_process$wait(timeout = 5000)
        }
      },
      error = function(error) {
        warning(
          paste0(
            "The tracked Ollama process could not be stopped cleanly: ",
            conditionMessage(error)
          ),
          call. = FALSE
        )
      }
    )
  }
  .ollama_process_state$process <- NULL

  # Now, check OS, and try standard stop for that one
  stop_results <- switch(
    operating_system,

    "Darwin" = stop_ollama_macos(),

    "Linux" = stop_ollama_linux(),

    "Windows" = stop_ollama_windows(),

    stop(
      paste0(
        "Force-stopping Ollama is not implemented for operating system: ",
        operating_system
      ),
      call. = FALSE
    )
  )

  # Wait for a reasonable amount of time
  deadline <- Sys.time() + wait_seconds

  repeat {
    status <- ollama_status(config)

    if (!status$reachable) {
      message("The previous Ollama service has stopped.")
      return(invisible(stop_results))
    }

    if (Sys.time() >= deadline) {
      stop(
        paste0(
          "An Ollama API is still responding at ",
          config$base_url,
          " after ",
          wait_seconds,
          " seconds.\n\n",
          "Possible explanations include:\n",
          "  - Ollama is running under another user account.\n",
          "  - Ollama is managed by a system service.\n",
          "  - The Ollama desktop application restarted it automatically.\n",
          "  - This R session lacks permission to stop it.\n\n",
          "The function did not attempt to use administrator privileges."
        ),
        call. = FALSE
      )
    }

    Sys.sleep(0.25)
  }
}

#

# get the log files for the user to read
ollama_log_files <- function() {
  c(
    stdout = .ollama_process_state$stdout_file %||% NA_character_,
    stderr = .ollama_process_state$stderr_file %||% NA_character_
  )
}


# OLLAMA Killers, specific to OS
# TESTED: MacOS : )
# STILL TEST: Windows, Linux
# These are OS specific because they use processx to run system commands
# maybe an admin issue with permissions, hopefully not @TODO CH
stop_ollama_macos <- function() {
  results <- list()

  # Ask the Ollama desktop application to quit normally.
  #
  # This is important because killing only the server process may allow the
  # desktop application to start it again automatically.
  results$quit_application <- run_system_command(
    command = "/usr/bin/osascript",
    args = c(
      "-e",
      'tell application "Ollama" to quit'
    )
  )

  # Give the application a brief opportunity to shut down normally.
  Sys.sleep(1)

  # Kill command-line processes named "ollama".
  #
  # pkill status 0 means at least one process was matched.
  # pkill status 1 means no process was matched, which is not an error here.
  results$kill_lowercase <- run_system_command(
    command = "/usr/bin/pkill",
    args = c("-x", "ollama")
  )

  # The desktop application process may be named "Ollama".
  results$kill_application <- run_system_command(
    command = "/usr/bin/pkill",
    args = c("-x", "Ollama")
  )

  validate_process_kill_result(
    results$kill_lowercase,
    acceptable_statuses = c(0L, 1L),
    description = "macOS ollama process termination"
  )

  validate_process_kill_result(
    results$kill_application,
    acceptable_statuses = c(0L, 1L),
    description = "macOS Ollama application termination"
  )

  invisible(results)
}

# linux
stop_ollama_linux <- function() {
  results <- list()

  pkill_path <- Sys.which("pkill")

  if (!nzchar(pkill_path)) {
    stop(
      paste0(
        "The `pkill` command could not be found. ",
        "R cannot force-stop the existing Ollama process."
      ),
      call. = FALSE
    )
  }

  results$kill_ollama <- run_system_command(
    command = pkill_path,
    args = c("-x", "ollama")
  )

  validate_process_kill_result(
    results$kill_ollama,
    acceptable_statuses = c(0L, 1L),
    description = "Linux Ollama process termination"
  )

  invisible(results)
}

# windows
stop_ollama_windows <- function() {
  results <- list()

  taskkill_path <- Sys.which("taskkill")

  if (!nzchar(taskkill_path)) {
    taskkill_path <- file.path(
      Sys.getenv("WINDIR"),
      "System32",
      "taskkill.exe"
    )
  }

  if (!file.exists(taskkill_path) && !nzchar(Sys.which("taskkill"))) {
    stop(
      paste0(
        "The Windows `taskkill` command could not be found. ",
        "R cannot force-stop the existing Ollama process."
      ),
      call. = FALSE
    )
  }

  results$kill_ollama <- run_system_command(
    command = taskkill_path,
    args = c(
      "/F",
      "/T",
      "/IM",
      "ollama.exe"
    )
  )

  # Windows taskkill often returns a nonzero status when no matching process
  # exists. We therefore inspect the result but rely on ollama_status() below
  # to determine whether the service actually stopped.
  if (
    results$kill_ollama$status != 0L &&
      nzchar(results$kill_ollama$stderr)
  ) {
    message(
      "Windows taskkill response: ",
      trimws(results$kill_ollama$stderr)
    )
  }

  invisible(results)
}
