#' Format backend errors for API responses
#'
#' Internal generic used by `codeminer_handle()` to convert backend errors
#' raised inside plumber endpoints into structured JSON responses. This
#' mechanism determines the HTTP status code, the JSON structure returned to
#' clients, and whether anything is logged to the server console.
#'
#' The API distinguishes between:
#'
#' - **Unexpected backend errors** (e.g., internal bugs, database issues)
#'   -> handled by `format_backend_error.default()`
#'
#' - **Expected user-facing CodeMiner errors** raised via
#'   [codeminer::codeminer_abort()]
#'   -> handled by `format_backend_error.codeminer_error()`
#'
#' Warnings and messages are handled separately by `codeminer_handle()` (via
#' `capture_cm_condition()`), but only if they have class `codeminer_warning` or
#' `codeminer_message`, and not `codeminer_database_condition`. They are
#' captured as structured objects with the same
#' shape as errors (class chain + message + data fields), so clients can
#' distinguish warning types and read structured fields. Base R
#' warnings/messages are not captured and never exposed to the client.
#'
#' @param e A condition object passed from the API handler.
#'
#' @return A named list with items `status`, `error_type` and `error_message`.
#'   `status` is the intended HTTP status code, applied to the plumber response
#'   by `codeminer_handler_factory()`'s wrapper once the promise resolves — it
#'   is not part of the client-facing payload. `error_type`/`error_message` are
#'   what plumber
#'   serialises to JSON. The latter should be a named list of one or more error
#'   messages where names can be used as bullet points with [cli::cli_abort()]
#'   (see [cli::cli_bullets()] for valid bullet types). If no bullet point is
#'   needed, then use '-' (ignored by [cli::cli_abort()]).
#'
#' @keywords internal
#' @noRd
format_backend_error <- function(e) {
  UseMethod("format_backend_error")
}

#' Default formatter for unexpected backend errors
#'
#' Handles non-CodeMiner errors that escape from endpoint execution. These
#' represent internal/unexpected failures (e.g. coding errors, missing fields,
#' database corruption) and are *not* intended for end-users.
#'
#' An error raised by DuckDB, at any depth of the error's `parent` chain, is
#' handled by [format_duckdb_error()] instead.
#'
#' Behaviour:
#' - Returns a `log` line with a reference and the full message, which the
#' request wrapper writes to server stderr so the issue appears in the API
#' logs.
#' - Sets HTTP status 500.
#' - Sends the client a general message and the reference. The error's own
#' message is not sent.
#' - Base R warnings/messages are not captured by the API handler and will not
#' be replayed to the client.
#'
#' @inheritParams format_backend_error
#'
#' @return A list containing `status` (500), `log` (the line for the server
#'   log), and the client-facing payload:
#'   - `error_type` (always "Backend Error")
#'   - `error_message` (a general message and the reference)
#'
#' @keywords internal
#' @exportS3Method
#' @noRd
format_backend_error.default <- function(e) {
  duckdb_error <- find_duckdb_error(e)
  if (!is.null(duckdb_error)) {
    return(format_duckdb_error(e, duckdb_error))
  }

  unexpected_error_response(e)
}

# What an unexpected error sends: its message can hold file paths or other
# internals, so it goes to the log and the client gets a reference to it.
unexpected_error_response <- function(e) {
  reference <- error_reference(e)
  list(
    status = 500,
    log = paste0(
      "Backend error ref=",
      reference,
      ": ",
      one_line(conditionMessage(e))
    ),
    error_type = "Backend Error",
    error_message = list(
      x = "The server reported an unexpected error.",
      i = paste0("If this persists, report it with reference ", reference, ".")
    )
  )
}

#' Find a DuckDB error in a condition's parent chain
#'
#' duckdb (1.5.6 or later) raises errors with class `duckdb_error`. dbplyr and
#' other callers wrap them, so the DuckDB error is often a `parent` of the
#' error that reaches the handler.
#'
#' @param e A condition.
#'
#' @return The first `duckdb_error` in the chain, or `NULL`.
#'
#' @keywords internal
#' @noRd
find_duckdb_error <- function(e) {
  while (!is.null(e)) {
    if (inherits(e, "duckdb_error")) {
      return(e)
    }
    e <- e$parent
  }
  NULL
}

# The time an error line is written, so a log read later can be placed.
log_time <- function() {
  format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
}

# A log line must stay on one line to be read as one event.
one_line <- function(text) {
  gsub("\\s*\n\\s*", " | ", text)
}

#' Formatter for errors raised by DuckDB
#'
#' A DuckDB error is a server-side failure (for example a table file that
#' cannot be read), and its message can hold file paths and generated SQL.
#'
#' Behaviour:
#' - Returns a `log` line with the error's class, a reference and the full
#'   message, which the request wrapper writes to server stderr.
#' - Sets HTTP status 500.
#' - Sends the client the class, a general message and the reference, so a
#'   report can be matched to the log line. The DuckDB message is not sent.
#'
#' @param e The error that reached the handler.
#' @param duckdb_error The `duckdb_error` found in its parent chain.
#'
#' @return A list containing `status` (500), `log` (the line for the server
#'   log), and the client-facing payload:
#'   - `error_type` – `"duckdb_error_<type>"` (DuckDB's error type in lower
#'     case, e.g. `"duckdb_error_io"`) and `"duckdb_error"`
#'   - `error_message` – a general message and the reference
#'
#' @keywords internal
#' @noRd
format_duckdb_error <- function(e, duckdb_error) {
  error_type <- duckdb_error$error_type %||% "unknown"
  error_class <- paste0(
    "duckdb_error_",
    gsub("[^a-z0-9]+", "_", tolower(error_type))
  )
  reference <- error_reference(e)

  summary <- if (identical(error_type, "IO")) {
    "The database could not be read. Please try again shortly."
  } else {
    "The database reported an unexpected error."
  }

  list(
    status = 500,
    log = paste0(
      "Backend error [",
      error_class,
      "] ref=",
      reference,
      ": ",
      one_line(conditionMessage(e))
    ),
    error_type = c(error_class, "duckdb_error"),
    error_message = list(
      x = summary,
      i = paste0("If this persists, report it with reference ", reference, ".")
    )
  )
}

# A short reference sent to the client and written to the log, so a report
# can be matched to its log line.
error_reference <- function(e) {
  substr(
    rlang::hash(list(Sys.time(), Sys.getpid(), conditionMessage(e))),
    1,
    8
  )
}

#' Formatter for errors about the database itself
#'
#' An error of class `codeminer_database_condition` (for example a database
#' at an unsupported schema version) concerns how the server was set up, not
#' the request, and its message holds the database's path.
#'
#' Behaviour:
#' - Returns a `log` line with a reference and the full message, which the
#'   request wrapper writes to server stderr.
#' - Sets HTTP status 500.
#' - Sends the client a general message and the reference. The error's own
#'   message is not sent.
#'
#' @inheritParams format_backend_error
#'
#' @return A list containing `status` (500), `log` (the line for the server
#'   log), and the client-facing payload:
#'   - `error_type` – `"codeminer_database_condition"`
#'   - `error_message` – a general message and the reference
#'
#' @keywords internal
#' @exportS3Method
#' @noRd
format_backend_error.codeminer_database_condition <- function(e) {
  reference <- error_reference(e)
  list(
    status = 500,
    log = paste0(
      "Backend error [codeminer_database_condition] ref=",
      reference,
      ": ",
      one_line(conditionMessage(e))
    ),
    error_type = "codeminer_database_condition",
    error_message = list(
      x = "The server's database is not available.",
      i = paste0("If this persists, report it with reference ", reference, ".")
    )
  )
}

#' Formatter for CodeMiner user-facing errors
#'
#' Handles errors raised via `codeminer_abort()`, which represent expected,
#' user-facing validation failures (e.g. invalid arguments, malformed inputs).
#'
#' Behaviour:
#' - **Does not log** a server warning (avoids log noise for anticipated
#'   errors).
#' - Sets HTTP status 422.
#' - Extracts the structured CLI message vector stored in the condition's
#'   `cli_message` attribute. This allows the client wrappers to faithfully
#'   recreate the exact bullet list produced by `[cli_abort()]`.
#'
#' Only errors with class `codeminer_error` use this method, apart from those
#' about the database itself (class `codeminer_database_condition`), which
#' have their own. All other errors fall back to
#' `format_backend_error.default()`.
#'
#' @inheritParams format_backend_error
#'
#' @return A list containing `status` (422), and the client-facing payload:
#'   - `error_type` – the CodeMiner-specific class chain (e.g.
#'     `c("codeminer_max_tree_codes_exceeded", "codeminer_error")`), so client
#'     errors mirror codeminer's native condition classes
#'   - `error_message` – the stored CLI message vector (as a named list)
#'
#' @keywords internal
#' @exportS3Method
#' @noRd
format_backend_error.codeminer_error <- function(e) {
  list(
    status = 422,
    # Send the codeminer-specific class chain (drop the base R condition
    # classes, which cli_abort re-adds client-side) so client errors mirror
    # codeminer's native condition classes.
    error_type = setdiff(class(e), c("rlang_error", "error", "condition")),
    # The original cli message vector, keeping its "x", "i" and "" names
    error_message = as.list(e$cli_message)
  )
}

#' Capture a codeminer warning/message as a structured object
#'
#' Internal helper used by `codeminer_handle()` to collect codeminer warnings
#' and messages. Each condition is captured with the same structure the error
#' path uses, so API clients receive warnings with the same shape as errors:
#'
#' - `type` — the codeminer-specific class chain (base condition classes
#'   dropped), mirroring `error_type`. Empty for a bare `codeminer_warning` /
#'   `codeminer_message`; the client re-adds the base class.
#' - `message` — the stored `cli_message` vector (or `conditionMessage()`),
#'   named for faithful bullet round-trip, mirroring `error_message`.
#' - any of the condition's own data fields (`missing_codes`, `table_type`,
#'   `table_meta`) that are present, so structured fields survive to the client.
#'
#' @keywords internal
#' @noRd
capture_cm_condition <- function(target, warn_env) {
  # Base classes the client re-adds (cli_warn/cli_inform rebuild these), so the
  # wire format carries only the codeminer-specific subclasses - symmetric with
  # `error_type` dropping the base rlang_error/error/condition classes.
  base_classes <- if (target == "warnings") {
    c("codeminer_warning", "rlang_warning", "warning", "condition")
  } else {
    c("codeminer_message", "rlang_message", "message", "condition")
  }

  function(cnd) {
    msg <- if (!is.null(cnd$cli_message)) {
      cnd$cli_message |>
        set_missing_names() |>
        as.list()
    } else {
      conditionMessage(cnd) |>
        set_missing_names() |>
        as.list()
    }

    captured <- list(
      type = setdiff(class(cnd), base_classes),
      message = msg
    )

    # Carry the condition's own structured data fields when present.
    for (field in c("missing_codes", "table_type", "table_meta")) {
      if (!is.null(cnd[[field]])) {
        captured[[field]] <- cnd[[field]]
      }
    }

    warn_env[[target]] <- c(warn_env[[target]], list(captured))

    # muffle if restart exists
    restart <- if (target == "warnings") "muffleWarning" else "muffleMessage"
    # Only muffle when restart is available (e.g., inside withCallingHandlers)
    if (!is.null(findRestart(restart))) {
      invokeRestart(restart)
    }
  }
}

# A message about the database itself (which one is in use, and where) is for
# whoever runs the server, so it is not sent to the client. Errors of the
# same class pass through to the error handler.
drop_database_message <- function(cnd) {
  if (inherits(cnd, "message") && !is.null(findRestart("muffleMessage"))) {
    invokeRestart("muffleMessage")
  }
}

codeminer_handle <- function(expr) {
  # setup
  warn_env <- new.env(parent = emptyenv())
  warn_env$warnings <- list()
  warn_env$messages <- list()

  error_response_class <- "error_response"

  # capture warnings and messages (codeminer_* class only)
  response_body <- tryCatch(
    withCallingHandlers(
      expr,
      codeminer_database_condition = drop_database_message,
      codeminer_warning = capture_cm_condition("warnings", warn_env),
      codeminer_message = capture_cm_condition("messages", warn_env)
    ),
    error = function(e) {
      # format errors and set `error_response_class`
      error_response <- format_backend_error(e)
      class(error_response) <- error_response_class
      error_response
    }
  )

  # determine whether request was successful or raised an error
  result_or_error_name <- ifelse(
    inherits(response_body, error_response_class),
    "error",
    "result"
  )

  # response body will be a list with items result/error, warnings, messages.
  # `error` also carries a `status` field (the intended HTTP status) and, for
  # unexpected errors, a `log` line —
  # codeminer_handler_factory()'s wrapper applies the status to the real
  # plumber response and writes the log line once the async future resolves,
  # then strips both
  # before the body is serialised (this function runs inside a background
  # worker, so it has no `res` of its own to mutate directly).
  #
  # Each warnings/messages entry is a structured object (type, message, optional
  # data fields - see capture_cm_condition()). The leading "Warnings: N" count
  # string is load-bearing: it keeps the array heterogeneous so the client's
  # simplifyVector = TRUE parse does not collapse the objects into a data frame.
  c(
    stats::setNames(list(unclass(response_body)), result_or_error_name),
    list(
      warnings = c(
        list(paste0("Warnings: ", length(warn_env$warnings))),
        warn_env$warnings
      ),
      messages = c(
        list(paste0("Messages: ", length(warn_env$messages))),
        warn_env$messages
      )
    )
  )
}

codeminer_handler_factory <- function(f) {
  force(f) # ensures function is captured correctly

  # Get the original function's formals (parameter list)
  original_formals <- rlang::fn_fmls(f)

  # Create wrapper that preserves signature for Swagger
  wrapper <- function(req, res) {
    # Extract args that match f's parameters from query and/or POST body
    all_args <- c(req$args, req$body)
    param_names <- intersect(rlang::fn_fmls_names(f), names(all_args))
    args <- all_args[param_names]

    # Runs the actual call (including the DB read) on a background worker, so
    # a slow/stuck request doesn't block the main process — /health and every
    # other request stay responsive. Workers are persistent (future::plan() in
    # run_codeminer_api_foreground()), so each pays its own DB-connect/cache
    # cost once, not per request.
    promises::future_promise({
      codeminer_handle(rlang::exec(f, !!!args))
    }) |>
      promises::then(
        onFulfilled = function(body) {
          if (!is.null(body$error$status)) {
            res$status <- body$error$status
            body$error$status <- NULL
          }
          # Written here, in the main process: a line written in the worker
          # does not appear in the server's stderr.
          if (!is.null(body$error$log)) {
            message(log_time(), " ", body$error$log)
            body$error$log <- NULL
          }
          body
        },
        onRejected = function(e) {
          # The worker process itself failed (as opposed to a normal R error,
          # which codeminer_handle already turns into a well-formed error
          # response above) — still return valid JSON rather than leaving the
          # request hanging on an unhandled rejection.
          response <- unexpected_error_response(e)
          res$status <- response$status
          message(log_time(), " ", response$log)
          list(
            error = response[c("error_type", "error_message")],
            warnings = list("Warnings: 0"),
            messages = list("Messages: 0")
          )
        }
      )
  }

  # Set the wrapper's formals to match the original function
  # This is what Swagger will inspect
  rlang::fn_fmls(wrapper) <- c(
    rlang::pairlist2(req = , res = ),
    original_formals
  )

  wrapper
}

#' Customise OpenAPI spec so POST endpoints use JSON request body
#'
#' Plumber auto-generates OpenAPI specs with all handler parameters as query
#' params, even for POST endpoints. This function post-processes the spec to
#' convert query parameters into a `requestBody` with JSON schema for POST
#' methods, so Swagger UI renders a JSON body editor instead of individual
#' query param inputs.
#'
#' GET endpoints are left unchanged.
#'
#' @param spec The auto-generated OpenAPI spec (a nested list)
#' @return The modified spec
#' @keywords internal
#' @noRd
post_body_api_spec <- function(spec) {
  for (path_name in names(spec$paths)) {
    post <- spec$paths[[path_name]]$post
    if (is.null(post)) {
      next
    }

    params <- post$parameters
    if (is.null(params) || length(params) == 0) {
      next
    }

    properties <- list()
    required <- character()

    for (p in params) {
      if (!identical(p[["in"]], "query")) {
        next
      }
      properties[[p$name]] <- p$schema
      if (isTRUE(p$required)) required <- c(required, p$name)
    }

    schema <- list(type = "object", properties = properties)
    if (length(required) > 0) {
      schema$required <- as.list(required)
    }

    post$requestBody <- list(
      required = TRUE,
      content = list(`application/json` = list(schema = schema))
    )
    post$parameters <- NULL
    spec$paths[[path_name]]$post <- post
  }
  spec
}

#' Ensure all elements of a character vector have names
#'
#' Used to guarantee that codeminer messages/warnings/errors, which may be named
#' or unnamed character vectors, are always named for consistent JSON
#' serialisation and round-trip to client-side CLI functions. Unnamed elements
#' are given the name specified by `missing` (default: "-").
#'
#' @param x Character vector (may be named or unnamed)
#' @param missing Name to assign to unnamed elements (default: "-")
#' @return Character vector with all elements named
#' @keywords internal
#' @noRd
set_missing_names <- function(x, missing = "-") {
  nm <- names(x)
  if (is.null(nm)) {
    return(purrr::set_names(x, missing))
  } else {
    nm[nm == "" | is.na(nm)] <- missing
    names(x) <- nm
  }
  x
}
