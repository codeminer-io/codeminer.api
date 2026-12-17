test_that("validate_api_url rejects invalid URLs", {
  # Not a string
  expect_error(
    validate_api_url(123),
    "must be a single string"
  )

  # Multiple strings
  expect_error(
    validate_api_url(c("http://test.com", "http://test2.com")),
    "must be a single string"
  )

  # Missing http/https
  expect_error(
    validate_api_url("test.com"),
    "must start with http:// or https://"
  )
})

test_that("validate_api_url removes trailing slash", {
  expect_equal(
    validate_api_url("http://localhost:8000/"),
    "http://localhost:8000"
  )

  expect_equal(
    validate_api_url("https://api.example.com/"),
    "https://api.example.com"
  )
})

test_that("validate_api_url accepts valid URLs", {
  expect_equal(
    validate_api_url("http://localhost:8000"),
    "http://localhost:8000"
  )

  expect_equal(
    validate_api_url("https://api.example.com"),
    "https://api.example.com"
  )
})

test_that("api_request handles connection errors gracefully", {
  withr::local_options(codeminer.api.url = "http://nonexistent.local:9999")

  # Should wrap httr2 error with helpful message
  expect_error(
    api_request(
      "/DESCRIPTION",
      body_params = list(pattern = "test", type = "icd10")
    ),
    "Failed to connect"
  )
})

test_that("api_request sends POST when body_params is provided", {
  skip_if_not_installed("httr2")

  withr::local_options(codeminer.api.url = "http://localhost:8000")

  captured_req <- NULL

  local_mocked_bindings(
    req_perform = function(req) {
      captured_req <<- req
      structure(list(), class = "httr2_response")
    },
    .package = "httr2"
  )

  local_mocked_bindings(
    resp_body_json = function(
      resp,
      simplifyVector = FALSE, # nolint: object_name_linter.
      bigint_as_char = FALSE
    ) {
      list(
        result = data.frame(
          code = "J45",
          description = "Asthma",
          code_type = "icd10",
          stringsAsFactors = FALSE
        )
      )
    },
    .package = "httr2"
  )

  result <- api_request(
    "/CODES",
    body_params = list(codes = "J45", type = "icd10")
  )

  expect_s3_class(result, "tbl_df")
  expect_true("code" %in% names(result))
})

test_that("api_request sends GET when body_params is NULL", {
  skip_if_not_installed("httr2")

  withr::local_options(codeminer.api.url = "http://localhost:8000")

  local_mocked_bindings(
    req_perform = function(req) {
      structure(list(), class = "httr2_response")
    },
    .package = "httr2"
  )

  local_mocked_bindings(
    resp_body_json = function(
      resp,
      simplifyVector = FALSE, # nolint: object_name_linter.
      bigint_as_char = FALSE
    ) {
      list(
        result = data.frame(
          code = "J45",
          description = "Asthma",
          code_type = "icd10",
          stringsAsFactors = FALSE
        )
      )
    },
    .package = "httr2"
  )

  result <- api_request(
    "/DESCRIPTION",
    query_params = list(pattern = "asthma", type = "icd10")
  )

  expect_s3_class(result, "tbl_df")
})

test_that("api_request wraps result as codeminer_codelist", {
  skip_if_not_installed("httr2")

  withr::local_options(codeminer.api.url = "http://localhost:8000")

  local_mocked_bindings(
    req_perform = function(req) {
      structure(list(), class = "httr2_response")
    },
    .package = "httr2"
  )

  local_mocked_bindings(
    resp_body_json = function(
      resp,
      simplifyVector = FALSE, # nolint: object_name_linter.
      bigint_as_char = FALSE
    ) {
      list(
        result = data.frame(
          code = "J45",
          description = "Asthma",
          code_type = "icd10",
          stringsAsFactors = FALSE
        )
      )
    },
    .package = "httr2"
  )

  result <- api_request(
    "/CODES",
    body_params = list(codes = "J45", type = "icd10")
  )

  expect_s3_class(result, "codeminer_codelist")
})

test_that("api_request returns raw response when .return_raw = TRUE", {
  skip_if_not_installed("httr2")

  withr::local_options(codeminer.api.url = "http://localhost:8000")

  mock_response <- structure(
    list(
      status_code = 200,
      headers = list(`content-type` = "application/json"),
      body = charToRaw('[{"code": "J45"}]')
    ),
    class = "httr2_response"
  )

  local_mocked_bindings(
    req_perform = function(req) mock_response,
    .package = "httr2"
  )

  result <- api_request(
    "/DESCRIPTION",
    body_params = list(pattern = "asthma", type = "icd10"),
    .return_raw = TRUE
  )

  expect_s3_class(result, "httr2_response")
})

test_that("check_api_connection returns TRUE for successful connection", {
  skip_if_not_installed("httr2")

  # Mock successful health check
  local_mocked_bindings(
    req_perform = function(req) {
      structure(
        list(
          status_code = 200,
          headers = list(`content-type` = "application/json"),
          body = charToRaw(paste0(
            '{"status": "ok", "service": "codeminer-api", ',
            '"version": "0.0.0.9001"}'
          ))
        ),
        class = "httr2_response"
      )
    },
    .package = "httr2"
  )

  local_mocked_bindings(
    resp_body_json = function(resp) {
      list(status = "ok", service = "codeminer-api", version = "0.0.0.9001")
    },
    .package = "httr2"
  )

  # Suppress cli output
  withr::local_options(cli.default_handler = function(...) {})

  result <- check_api_connection("http://localhost:8000")
  expect_true(result)
})

test_that("check_api_connection returns FALSE for failed connection", {
  skip_if_not_installed("httr2")

  # Mock failed connection
  local_mocked_bindings(
    req_perform = function(req) {
      stop("Connection refused")
    },
    .package = "httr2"
  )

  # Suppress cli output
  withr::local_options(cli.default_handler = function(...) {})

  result <- check_api_connection("http://nonexistent.local:9999")
  expect_false(result)
})

test_that("captured_message_bullets recreates cli vector", {
  # JSON cannot have duplicate keys, so names for `list(i = "x", i = "y")` get
  # adjusted during serialisation to JSON
  captured <- list("i.1" = "Hello", "i.2" = "World")

  # captured_message_bullets() takes the first letter of
  # each name
  out <- captured_message_bullets(captured)

  expect_equal(out, c("i" = "Hello", "i" = "World"))
})

test_that("client replays warnings and messages via CLI", {
  messages <- list(
    "Messages: 1",
    list(type = character(0), message = list("i" = "one"))
  )
  warnings <- list(
    "Warnings: 1",
    list(type = character(0), message = list("!" = "two"))
  )

  withr::local_options(cli.default_handler = cli::cli_sitrep)

  expect_snapshot(
    print_captured_warnings_and_messages(list(
      messages = messages,
      warnings = warnings
    ))
  )
})

test_that("client re-raises warnings with class chain and data fields", {
  # Structured wire format with a subclassed warning carrying data fields.
  warnings <- list(
    "Warnings: 1",
    list(
      type = "codeminer_missing_codes",
      message = list("!" = "Codes not found", "*" = "ZZ9"),
      missing_codes = c("ZZ9", "YY8"),
      table_type = "lookup"
    )
  )

  w <- rlang::catch_cnd(
    print_captured_warnings_and_messages(list(warnings = warnings)),
    classes = "warning"
  )

  # Full class chain reconstructed (base codeminer_warning re-added client-side)
  expect_s3_class(w, "codeminer_missing_codes")
  expect_s3_class(w, "codeminer_warning")
  # Data fields reattached to the condition
  expect_identical(w$missing_codes, c("ZZ9", "YY8"))
  expect_identical(w$table_type, "lookup")
})

test_that("api_request raises a DuckDB error with the server's classes", {
  withr::local_options(codeminer.api.url = "http://localhost:8000")

  local_mocked_bindings(
    req_perform = function(req) {
      rlang::abort(
        "HTTP 500 Internal Server Error.",
        class = c("httr2_http_500", "httr2_http", "httr2_error"),
        resp = structure(list(), class = "httr2_response")
      )
    },
    resp_body_json = function(resp, ...) {
      list(
        error = list(
          error_type = list("duckdb_error_io", "duckdb_error"),
          error_message = list(
            x = "The database could not be read. Please try again shortly.",
            i = "If this persists, report it with reference 1a2b3c4d."
          )
        )
      )
    },
    .package = "httr2"
  )

  error <- expect_error(
    api_request("/CODES", body_params = list(codes = "J45", type = "ICD-10")),
    class = "duckdb_error_io"
  )
  expect_s3_class(error, "duckdb_error")
  expect_match(conditionMessage(error), "reference 1a2b3c4d")
})
