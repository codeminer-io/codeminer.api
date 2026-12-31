# Developer Guide

## Overview

The `codeminer.api` package has two primary responsibilities:

1.  To expose functions from the `codeminer` package as REST API
    endpoints using `plumber`.
2.  To provide client wrapper functions
    ([`CODES()`](https://codeminer-io.github.io/codeminer.api/reference/CODES.md),
    [`DESCRIPTION()`](https://codeminer-io.github.io/codeminer.api/reference/DESCRIPTION.md),
    etc.) that behave identically to the original `codeminer` functions
    — including their outputs, user-facing messages, warnings, and
    errors.

The client wrappers are designed to be drop-in replacements for the
local `codeminer` functions, except that computation is performed by the
API.

## API Architecture

The API router is constructed by
[`create_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/create_codeminer_api.md),
which sequentially adds endpoint helper functions. Each endpoint:

- is defined in `R/endpoints.R`
- wraps a backend `codeminer::*` function
- uses a unified handler factory (`codeminer_handler_factory()`) to
  ensure consistent condition-capture, error formatting, and JSON
  structure.

The overall structure:

    create_codeminer_api()
     ├── add_health_endpoint()         # GET
     ├── add_description_endpoint()    # POST
     ├── add_codes_endpoint()          # POST
     ├── add_codes_like_endpoint()     # POST
     ├── add_children_endpoint()       # POST
     ├── add_n_children_endpoint()     # POST
     ├── add_parents_endpoint()        # POST
     ├── add_n_parents_endpoint()      # POST
     ├── add_attributes_for_endpoint() # POST
     ├── add_has_attributes_endpoint() # POST
     ├── add_relationship_types_from_endpoint()  # POST
     ├── add_relationship_types_to_endpoint()    # POST
     ├── add_map_endpoint()            # POST
     └── add_metadata_endpoint()       # GET

## Adding New Endpoints

To add a new endpoint:

### 1. Create endpoint helper

Add a new function to `R/endpoints.R`:

    add_myendpoint_endpoint <- function(pr) {
      pr$handle(
        method = "POST",
        path = "/myendpoint",
        handler = codeminer_handler_factory(
          function(arg1, arg2 = NULL) {
            codeminer::my_function(arg1, arg2)
          }
        )
      )
      pr
    }

### 2. Register the endpoint

Add your helper to
[`create_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/create_codeminer_api.md):

    create_codeminer_api <- function() {
      pr <- plumber::pr()

      pr <- add_health_endpoint(pr)
      pr <- add_description_endpoint(pr)
      pr <- add_codes_endpoint(pr)
      
      # new endpoint
      pr <- add_myendpoint_endpoint(pr)

      pr
    }

### 3. Add a unit test

Use the standard helper:

    test_endpoint_addition(
      add_myendpoint_endpoint,
      "myendpoint",
      "/myendpoint"
    )

This checks that:

- the endpoint function exists and can be called
- the path is added to the router
- the router exposes the expected route

## Condition Handling and Design Rationale

`codeminer` backend functions use custom wrappers around `cli_inform()`,
`cli_warn()`, and `cli_abort()` to create structured conditions with
custom classes such as:

- `codeminer_message`
- `codeminer_warning`
- `codeminer_error`

These wrappers embed:

- original CLI message vectors (e.g., `c("i" = "info", "!" = "warn")`)
- the primary class for dispatch
- optional subclasses for more specific error types

The original message vector is stored in a `cli_message` attribute.

The API must:

1.  Capture these structured conditions reliably;
2.  Serialise them to JSON in a deterministic way;
3.  Allow the client wrapper to reconstruct the original CLI structure
    exactly.

## How Backend Conditions Are Captured

All API endpoint calls are wrapped using `codeminer_handler_factory()`,
which delegates to `codeminer_handle()`.

`codeminer_handle()`:

- runs the backend expression under
  [`withCallingHandlers()`](https://rdrr.io/r/base/conditions.html);
- intercepts:
  - `codeminer_warning`
  - `codeminer_message`
- extracts the message text or the `cli_message` attribute via
  `capture_cm_condition()`;
- stores conditions in a nested list structure;

Example pipeline:

``` r

codeminer_handle(
  withCallingHandlers(
    backend_expression,
    codeminer_warning = capture_cm_condition("warnings", warn_env),
    codeminer_message = capture_cm_condition("messages", warn_env)
  ),
  res
)
```

Warnings and messages are captured into:

``` r

warnings = list(
  "Warnings: N",
  list("!", "text A"),
  list("i", "text B"),
  ...
)
```

A similar structure is built for `messages`.

Errors are formatted by S3 method dispatch via `format_backend_error()`:

- default R errors -\> 500 status, with a general message and a
  reference
- codeminer errors -\> 422 status, preserving `cli_message`
- DuckDB errors (class `duckdb_error`) -\> 500 status, with a general
  message and a reference
- errors about the database itself (class
  `codeminer_database_condition`, for example an unsupported schema
  version) -\> 500 status, with a general message and a reference

A message of class `codeminer_database_condition`, such as “Using
database at …”, is not sent to the client. The server prints the
database’s path once when it starts.

## Reading the Server Log

For any error with status 500 (an unexpected error, a DuckDB error or an
error about the database), the client is sent a general message and a
short reference. The full message, which can hold file paths and SQL, is
written to the server’s log on one line with the same reference:

    2026-12-31 07:20:21 GMT Backend error [codeminer_database_condition] ref=5a3b735e: Database at ...
    2026-12-31 07:20:24 GMT Backend error ref=91c0d2aa: object 'x' not found

Where the log is depends on how the server was started:

- **Foreground**
  ([`run_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/run_codeminer_api.md)):
  the R console it runs in.
- **Background** (`run_codeminer_api(background = TRUE)`): call
  `$read_error()` on the handle it returns. Each call returns only what
  the server has written since the last call, and that is everything it
  writes, not errors alone. To keep the whole log, start the server with
  `log_file` (see below).
- **In a container**: the container’s output, read with
  `docker logs <container>` or `docker compose logs <service>`. Add `-f`
  to follow it. The log is removed with the container, so
  `docker compose down` loses it and a stop or restart keeps it.

To find one error, search the log for the reference the client was
given, for example `docker logs <container> 2>&1 | grep 5a3b735e`. For a
background server:

``` r

server <- run_codeminer_api(background = TRUE, log_file = "api.log")

# After an error
grep("5a3b735e", readLines("api.log"), value = TRUE)
```

The file holds everything the server has written since it started, and
stays after the server stops. It is replaced the next time a server is
started with the same `log_file`. Each error line starts with the time
it was written.

## JSON Output Schema

Every successful API response returns:

``` json
{
  "result": <data structure returned by codeminer>,
  "warnings": [ list entries ],
  "messages": [ list entries ]
}
```

Every error response returns:

    {
      "error": {
        "error_type": "<class>",
        "error_message": { named cli message vector }
    },
      "warnings": [...],
      "messages": [...]
    }

This makes the schema consistent regardless of success, warning, or
error.

## Client-Side Reconstruction of Messages and Errors

Client wrapper functions:

1.  Make API requests using `api_request()`;
2.  Parse JSON into R structures using
    [`httr2::resp_body_json()`](https://httr2.r-lib.org/reference/resp_body_raw.html);
3.  Reconstruct CLI messages and warnings via:

``` r

print_captured_warnings_and_messages(parsed)
```

4.  Print them using `cli_inform()` / `cli_warn()` to ensure identical
    output.

Errors are replayed using:

``` r

cli::cli_abort(
  convert_captured_message_to_cli_message_vector(error_list),
  class = parsed$error$error_type[[1]],
  call = call
)
```

Thus, from the R user’s perspective, calling:

``` r

codeminer.api::CODES(...)
```

feels identical to using the local:

``` r

codeminer::CODES(...)
```

## Background Mode During Development

Running the API in background mode
(`run_codeminer_api(background = TRUE)`) launches the server in a fresh
R session.

Important implications:

- Any local changes to the package source require reinstalling before
  restarting the background API.
- Environment variables (especially `CODEMINER_DB_PATH`) are inherited
  from the parent process.

## Special handling notes

- **`depth = Inf`**: JSON has no `Inf` literal. The client sends `"Inf"`
  as a string; the server converts it back via `as.numeric("Inf")`.
- **`col_filters`**: Can be `"default"` (string), `NULL` (JSON null), or
  a table-keyed object — top-level keys `lookup` / `relationship` /
  `mapping`, then code type (or `"from > to"` pair), then
  `column: [values]`, e.g.
  `{"lookup": {"SNOMED CT": {"active_concept": ["1"]}}}`. The server
  passes it through as-is since `codeminer` handles all three forms.
  Each table entry replaces that table’s default filters wholesale; a
  JSON `null` for a table key means “that table unfiltered”; entries
  that match no registered table/column/value come back as structured
  warnings in the response envelope. The pre-existing flat
  `{"column": [values]}` form is rejected by `codeminer` with a
  structured 422.
- **`relationship_types`**: The client normalises codelists/data frames
  to a character vector before sending. The server receives a character
  vector or NULL.
- **Missing parameters**: The handler factory uses
  [`intersect()`](https://rdrr.io/r/base/sets.html) to only pass
  parameters that were actually sent in the request body. Unsent
  parameters use the handler’s default values.
