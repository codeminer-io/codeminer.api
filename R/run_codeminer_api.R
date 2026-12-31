#' Validate CodeMiner database path
#'
#' Internal function to validate that CODEMINER_DB_PATH is set and points to
#' an existing file. This should eventually be exported from the codeminer
#' package.
#'
#' @param use_cli Logical. Use cli for nice error messages? (default TRUE)
#'   Set to FALSE for simpler errors in background processes.
#'
#' @return The validated database path (invisibly)
#' @keywords internal
#' @noRd
validate_codeminer_db_path <- function(use_cli = TRUE) {
  db_path <- Sys.getenv("CODEMINER_DB_PATH", unset = "")

  if (db_path == "") {
    if (use_cli) {
      cli::cli_abort(c(
        "The {.envvar CODEMINER_DB_PATH} environment variable is not set.",
        "i" = "Set it in your {.file .Renviron} file:",
        " " = "{.code usethis::edit_r_environ()}",
        " " = "Then add: {.code CODEMINER_DB_PATH=/path/to/database.db}",
        "i" = "Or set it for this session:",
        " " = "{.code Sys.setenv(CODEMINER_DB_PATH = '/path/to/database.db')}"
      ))
    } else {
      stop("CODEMINER_DB_PATH environment variable is not set")
    }
  }

  if (!file.exists(db_path)) {
    if (use_cli) {
      cli::cli_abort(c(
        "Database file not found at {.envvar CODEMINER_DB_PATH}.",
        "x" = "Path: {.path {db_path}}",
        "i" = "Check that the path is correct and the file exists."
      ))
    } else {
      stop("Database file not found at: ", db_path)
    }
  }

  invisible(db_path)
}

#' Run CodeMiner API in foreground mode (internal)
#'
#' Internal function that validates environment and launches the API server.
#' This is called by [run_codeminer_api()] and by background processes via
#' [callr::r_bg()]. Users should call [run_codeminer_api()] instead.
#'
#' @param host Host address (default "127.0.0.1")
#' @param port Port number (default 8000)
#' @param docs Logical. Should Swagger docs be enabled? (default TRUE)
#' @param quiet Logical. Suppress startup messages? (default FALSE)
#' @param ... Additional arguments passed to [plumber::pr_run()]
#'
#' @return Does not return in normal operation (blocks until server stops)
#' @keywords internal
#' @export
run_codeminer_api_foreground <- function(
  host = "127.0.0.1",
  port = 8000,
  docs = TRUE,
  quiet = FALSE,
  ...
) {
  # Validate CODEMINER_DB_PATH
  validate_codeminer_db_path()

  # Build the API router (also sets the future::plan() worker pool — see
  # create_codeminer_api())
  pr <- create_codeminer_api()

  # Docs toggle
  if (!docs) {
    pr <- plumber::pr_set_docs(pr, FALSE)
  }

  # Launch message
  if (!quiet) {
    cli::cli_alert_info("Starting CodeMiner API at {.url http://{host}:{port}}")
    cli::cli_alert_info(
      "Using database at {.file {Sys.getenv('CODEMINER_DB_PATH')}}"
    )
  }

  # Run the API (blocks until stopped)
  plumber::pr_run(pr, host = host, port = port, quiet = quiet, ...)
}

#' Run the CodeMiner API
#'
#' Start the CodeMiner API server in either foreground or background mode.
#' The API exposes CodeMiner functionality as REST endpoints.
#'
#' @param host Host address (default "127.0.0.1")
#' @param port Port number (default 8000)
#' @param background Logical. Run API in the background? (default FALSE)
#'   When TRUE, returns a process handle that can be used to manage the server.
#' @param docs Logical. Should Swagger docs be enabled? (default TRUE)
#' @param quiet Logical. Suppress startup messages? (default FALSE)
#' @param timeout In background mode, how many seconds to wait for the server
#'   to answer its `/health` endpoint before giving up (default 60).
#' @param log_file In background mode, a file to write the server's log to,
#'   so that it can be read at any time and is kept after the server stops.
#'   An existing file is replaced. With the default, `NULL`, the log is read
#'   through the process handle (see Background Mode).
#' @param ... Additional arguments passed to [plumber::pr_run()]
#'
#' @return
#' - In foreground mode: Blocks until server is stopped (Ctrl+C)
#' - In background mode: Returns invisibly a [callr::r_bg] process object
#'
#' @section Background Mode:
#' When `background = TRUE`, the function waits until the server answers its
#' `/health` endpoint, so queries can be sent as soon as it returns. If the
#' process dies, or the server does not answer within `timeout` seconds, it
#' stops the process and gives an error that includes the server's output.
#'
#' The process handle it returns has these methods:
#'
#' - `$is_alive()` - Check if the server is still running
#' - `$kill()` - Stop the server
#' - `$get_pid()` - Get the process ID
#' - `$read_output()` - Read server output
#' - `$read_error()` - Read the server's log
#'
#' `$read_error()` returns what the server has written since it was last
#' called, and each line can be read only once. To keep the whole log, give
#' `log_file`: the log then goes to that file, and `$read_error()` is not
#' available.
#'
#' @section Environment Variables:
#' The `CODEMINER_DB_PATH` environment variable must be set to the path
#' of your CodeMiner database. The value from the parent session is passed
#' explicitly to the background process. Project-level `.Renviron` files are
#' intentionally not loaded in the background process, so the value you set
#' via `Sys.setenv()` in your interactive session always takes precedence.
#'
#' @section Background mode runs the installed package:
#' With `background = TRUE` the server runs in a fresh R session (via
#' [callr::r_bg()]) that loads the **installed** `codeminer.api` — it does not
#' pick up `devtools::load_all()` or other uninstalled source edits. After
#' changing an endpoint or the router, reinstall (`R CMD INSTALL .` /
#' `devtools::install()`) before the change takes effect in background mode.
#' This is also why integration tests that drive a background server test the
#' installed build; CI installs the package first, so it is unaffected.
#'
#' @examples
#' \dontrun{
#' # Start in foreground (blocks until Ctrl+C)
#' run_codeminer_api()
#'
#' # Start in background
#' bg <- run_codeminer_api(background = TRUE)
#'
#' # Check if it's running
#' bg$is_alive()
#'
#' # Stop the server
#' bg$kill()
#'
#' # Custom host and port
#' run_codeminer_api(host = "0.0.0.0", port = 9000)
#' }
#'
#' @export
run_codeminer_api <- function(
  host = "127.0.0.1",
  port = 8000,
  background = FALSE,
  docs = TRUE,
  quiet = FALSE,
  timeout = 60,
  log_file = NULL,
  ...
) {
  if (!is.null(log_file)) {
    if (!rlang::is_string(log_file) || !nzchar(log_file)) {
      cli::cli_abort("{.arg log_file} must be a single file path.")
    }
    if (!background) {
      cli::cli_abort(c(
        "{.arg log_file} is for background mode.",
        "i" = "In foreground mode the log is written to the console."
      ))
    }
    log_file <- normalizePath(log_file, mustWork = FALSE)
  }
  if (background) {
    # Validate early before spawning background process
    validate_codeminer_db_path()

    # Check if port is already in use
    port_con <- tryCatch(
      suppressWarnings(socketConnection(host, port, open = "r", timeout = 1)),
      error = function(e) NULL
    )
    if (!is.null(port_con)) {
      close(port_con)
      cli::cli_abort(c(
        "Port {port} on {.val {host}} is already in use.",
        "i" = "Stop the existing service or use a different port:",
        " " = "{.code run_codeminer_api(port = {port + 1L}, background = TRUE)}"
      ))
    }

    # Run in background process by calling the foreground function.
    #
    # IMPORTANT (dev gotcha): this child process is a fresh R session that loads
    # the *installed* codeminer.api via `codeminer.api::` — it does NOT see
    # `devtools::load_all()` / uninstalled source changes. So the API it serves
    # is whatever was last `R CMD INSTALL`-ed, even if you've edited the package
    # since. Integration tests that drive a background server (e.g.
    # `test-client-integration.R`) therefore test the INSTALLED build: reinstall
    # the package before running them, or they silently exercise stale code.
    # CI is unaffected because it installs the package before testing.
    bg <- callr::r_bg(
      func = function(host, port, docs, quiet, ...) {
        # The foreground function validates, builds the router and runs the API
        codeminer.api::run_codeminer_api_foreground(
          host = host,
          port = port,
          docs = docs,
          quiet = quiet,
          ...
        )
      },
      args = list(
        host = host,
        port = port,
        docs = docs,
        quiet = quiet,
        ...
      ),
      env = c(
        callr::rcmd_safe_env(),
        CODEMINER_DB_PATH = Sys.getenv("CODEMINER_DB_PATH"),
        # Prevent child process from loading project .Renviron, which could
        # override CODEMINER_DB_PATH with a stale or different value
        R_ENVIRON_USER = ""
      ),
      stderr = log_file %||% "|",
      supervise = TRUE
    )

    api_url <- paste0("http://", host, ":", port)
    wait_for_api(bg, local_api_url(host, port), timeout)

    # Update client URL option to match the running server
    options(codeminer.api.url = api_url)

    if (!quiet) {
      cli::cli_alert_success(
        "CodeMiner API running in background at {.url {api_url}}"
      )
      cli::cli_alert_info("Check status: {.code bg$is_alive()}")
      cli::cli_alert_info("Stop server: {.code bg$kill()}")
    }

    return(invisible(bg))
  }

  # Foreground mode - call internal function
  run_codeminer_api_foreground(
    host = host,
    port = port,
    docs = docs,
    quiet = quiet,
    ...
  )
}

#' The URL to reach a server on this machine listening on `host`
#' @keywords internal
#' @noRd
local_api_url <- function(host, port) {
  if (host %in% c("0.0.0.0", "::", "")) {
    host <- "127.0.0.1"
  }
  paste0("http://", host, ":", port)
}

#' Wait until a background server answers `/health`
#'
#' Polls until the server responds, the process dies, or `timeout` seconds
#' pass. On failure the process is killed and the error includes its output.
#' @keywords internal
#' @noRd
wait_for_api <- function(
  bg,
  url,
  timeout = 60,
  interval = 0.2,
  call = rlang::caller_env()
) {
  if (!is.numeric(timeout) || length(timeout) != 1 || is.na(timeout)) {
    cli::cli_abort("{.arg timeout} must be a single number.", call = call)
  }
  deadline <- Sys.time() + timeout
  health <- httr2::request(paste0(url, "/health")) |>
    httr2::req_timeout(max(1, interval))
  repeat {
    if (!bg$is_alive()) {
      cli::cli_abort(
        c(
          "Failed to start API in background mode.",
          "x" = "The server process stopped before it was ready.",
          "i" = "Error output:",
          " " = "{server_output(bg)}"
        ),
        call = call
      )
    }
    ready <- tryCatch(
      {
        httr2::req_perform(health)
        TRUE
      },
      error = function(e) FALSE
    )
    if (ready) {
      return(invisible(TRUE))
    }
    if (Sys.time() > deadline) {
      bg$kill()
      cli::cli_abort(
        c(
          "Failed to start API in background mode.",
          "x" = paste(
            "{.url {url}/health} did not answer within",
            "{timeout} second{?s}."
          ),
          "i" = "The server process has been stopped. Error output:",
          " " = "{server_output(bg)}"
        ),
        call = call
      )
    }
    Sys.sleep(interval)
  }
}

#' The stderr of a stopped background server, for error messages
#' @keywords internal
#' @noRd
server_output <- function(bg) {
  log_file <- tryCatch(bg$get_error_file(), error = function(e) NULL)
  # A handle that keeps the log itself gives "|" in place of a path
  out <- if (is.null(log_file) || !file.exists(log_file)) {
    tryCatch(bg$read_all_error(), error = function(e) "")
  } else {
    tryCatch(
      paste(readLines(log_file, warn = FALSE), collapse = "\n"),
      error = function(e) ""
    )
  }
  if (nzchar(trimws(out))) out else "(none)"
}
