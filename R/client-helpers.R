#' Validate API URL format
#'
#' @param url Character. API base URL
#' @return The validated URL with trailing slash removed
#' @keywords internal
#' @noRd
validate_api_url <- function(url, call = rlang::caller_env()) {
  if (!rlang::is_string(url)) {
    cli::cli_abort(
      c("API URL must be a single string", "i" = "You supplied: {.type {url}}"),
      call = call
    )
  }

  if (!grepl("^https?://", url)) {
    cli::cli_abort(
      "API URL must start with http:// or https://, got: {.val {url}}",
      call = call
    )
  }

  # Remove trailing slash for consistent endpoint building
  sub("/$", "", url)
}

#' The API base URL for this session
#'
#' The `codeminer.api.url` option, else the `CODEMINER_BASE_URL` environment
#' variable, else `http://127.0.0.1:8000`.
#' @keywords internal
#' @noRd
api_url <- function(call = rlang::caller_env()) {
  url <- getOption("codeminer.api.url")
  if (is.null(url)) {
    env <- Sys.getenv("CODEMINER_BASE_URL")
    url <- if (nzchar(env)) env else "http://127.0.0.1:8000"
  }
  validate_api_url(url, call)
}

#' Resolve a version argument through the shared `codeminer.*_version` options
#'
#' `"latest"` (the argument default) means the option's entry for `key`, as
#' [codeminer::option_version()] resolves it, so one setting drives both
#' packages. Any other value is sent as given.
#' @keywords internal
#' @noRd
resolve_version_arg <- function(value, type, key) {
  if (!identical(value, "latest")) {
    return(value)
  }
  codeminer::option_version(type, key)
}

mapping_key <- function(from, to) {
  if (is.null(from) || is.null(to)) {
    return(NULL)
  }
  paste(from, ">", to)
}

#' Make a request to the CodeMiner API
#'
#' @param endpoint Character. API endpoint path (e.g., "/DESCRIPTION")
#' @param query_params List. Named list of query parameters (for GET requests)
#' @param body_params List. Named list of body parameters (for POST requests).
#'   When non-NULL, the request is sent as POST with a JSON body.
#' @param .return_raw Logical. If `TRUE`, return raw httr2 response object.
#'   If `FALSE` (default), parse JSON and return as tibble.
#' @param .parse_result Optional function applied to the parsed `result` field
#'   in place of the default tibble coercion. Use for endpoints whose result is
#'   not a single codelist (e.g. `list(nodes, edges)`).
#' @param auth Authentication strategy (see [auth_strategies]). Applied as
#'   the final step before the request is performed, so strategies may
#'   modify any aspect of the otherwise-built request.
#'
#' @return A tibble (if `.return_raw = FALSE`) or httr2 response object
#' @keywords internal
#' @noRd
api_request <- function(
  endpoint,
  query_params = list(),
  body_params = NULL,
  .return_raw = FALSE,
  .parse_result = NULL,
  auth = auth_current(),
  call = rlang::caller_env()
) {
  url <- api_url(call)
  full_url <- paste0(url, endpoint)

  response <- tryCatch(
    {
      req <- httr2::request(full_url)

      if (!is.null(body_params)) {
        req <- req |>
          httr2::req_method("POST") |>
          httr2::req_body_json(body_params)
      } else {
        req <- req |>
          httr2::req_url_query(!!!query_params, .multi = "explode")
      }

      req <- auth(req)

      req |> httr2::req_perform()
    },

    # ---- HANDLE ALL HTTP ERROR CODES HERE (400–599) ----
    httr2_http = function(e) {
      # Try to read structured JSON body from plumber
      parsed <- tryCatch(
        httr2::resp_body_json(e$resp),
        error = function(e2) list(message = conditionMessage(e))
      )

      # Extract structured fields if present
      error_list <- parsed$error$error_message %||% conditionMessage(e)

      # Replay warnings/messages locally
      print_captured_warnings_and_messages(parsed)

      # Raise a structured CLI error, mirroring codeminer's native condition
      # class chain (cli_abort re-adds the base rlang_error/error/condition).
      cli::cli_abort(
        c(
          convert_captured_message_to_cli_message_vector(error_list)
        ),
        class = unlist(parsed$error$error_type),
        call = call
      )
    },

    # ---- NON-HTTP ERRORS (timeouts, DNS failures, etc.) ----
    httr2_error = function(e) {
      cli::cli_abort(
        c(
          "x" = "Failed to connect to CodeMiner API",
          "i" = conditionMessage(e),
          "i" = "Check with check_api_connection()",
          "i" = paste0("API URL: ", full_url)
        ),
        call = call
      )
    }
  )

  if (.return_raw) {
    return(response)
  }

  # ---- SUCCESS ----
  # bigint_as_char = TRUE prevents SNOMED code rounding (issue #6)
  parsed <- httr2::resp_body_json(
    response,
    simplifyVector = TRUE,
    bigint_as_char = TRUE
  )

  # Replay warnings/messages in client
  print_captured_warnings_and_messages(parsed)

  if (!is.null(.parse_result)) {
    return(.parse_result(parsed$result))
  }

  result <- tibble::as_tibble(parsed$result)

  # Wrap as codeminer_codelist if it has the expected columns
  if (all(c("code", "description", "code_type") %in% names(result))) {
    class(result) <- c("codeminer_codelist", class(result))
  }

  result
}

#' Check if CodeMiner API is available
#'
#' Tests connection to the CodeMiner API by calling the /health endpoint.
#' Provides diagnostic information about the connection status.
#'
#' @param url Character. API base URL. Defaults to the `codeminer.api.url`
#'   option, else the `CODEMINER_BASE_URL` environment variable, else
#'   `http://127.0.0.1:8000`.
#'
#' @return Invisibly returns `TRUE` if API is reachable, `FALSE` otherwise.
#'   Also prints diagnostic messages.
#'
#' @examples
#' \dontrun{
#' # Check default API
#' check_api_connection()
#'
#' # Check custom URL
#' check_api_connection("http://myserver:9000")
#' }
#'
#' @export
check_api_connection <- function(url = api_url()) {
  url <- validate_api_url(url)

  tryCatch(
    {
      response <- httr2::request(paste0(url, "/health")) |>
        httr2::req_timeout(5) |>
        httr2::req_perform()

      body <- httr2::resp_body_json(response)
      cli::cli_alert_success("API is available at {.url {url}}")
      cli::cli_alert_info("Service: {body$service}, Version: {body$version}")
      invisible(TRUE)
    },
    error = function(e) {
      cli::cli_alert_danger("Failed to connect to API at {.url {url}}")
      cli::cli_alert_info("Error: {conditionMessage(e)}")
      cli::cli_alert_info(
        "Start API with: {.code run_codeminer_api(background = TRUE)}"
      )
      invisible(FALSE)
    }
  )
}

print_captured_warnings_and_messages <- function(resp) {
  # Drop the leading "Warnings: N" / "Messages: N" count element, then replay
  # each captured condition with its class chain and data fields - mirroring how
  # errors round-trip, so an R client sees the same condition classes as a
  # direct codeminer call.
  if (length(resp$warnings)) {
    for (w in resp$warnings[-1]) {
      replay_captured_condition(w, "codeminer_warning", cli::cli_warn)
    }
  }
  if (length(resp$messages)) {
    for (m in resp$messages[-1]) {
      replay_captured_condition(m, "codeminer_message", cli::cli_inform)
    }
  }
}

#' Re-raise a captured warning/message client-side
#'
#' Rebuilds a codeminer condition from its structured wire representation
#' (`type`, `message`, optional data fields) and re-raises it via `emit`
#' (`cli::cli_warn` or `cli::cli_inform`). The base codeminer class
#' (`base_class`) is re-added to the server-sent `type`, and data fields are
#' passed through as `...` so they reattach to the condition - symmetric with
#' the error path's `cli::cli_abort(..., class = error_type)`.
#'
#' @keywords internal
#' @noRd
replay_captured_condition <- function(captured, base_class, emit) {
  msg <- convert_captured_message_to_cli_message_vector(captured$message)
  cnd_class <- c(unlist(captured$type, use.names = FALSE), base_class)
  fields <- captured[setdiff(names(captured), c("type", "message"))]

  rlang::exec(emit, message = msg, class = cnd_class, !!!fields)
}

convert_captured_message_to_cli_message_vector <- function(captured_message) {
  if (is.null(names(captured_message))) {
    return(captured_message)
  } else {
    captured_message |>
      purrr::set_names(\(nm) substr(nm, 1, 1)) |>
      unlist(use.names = TRUE)
  }
}
