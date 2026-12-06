test_that("Client functions outputs match equivalent codeminer functions", {
  skip_on_cran()
  skip_if_not_installed("codeminer")
  skip_if_not_installed("callr")
  skip_if_not_installed("httr2")
  skip_if_offline()

  # Database is set up by tests/testthat/setup.R

  # Start API in background.
  # NOTE: the background server runs the *installed* codeminer.api (it loads the
  # package in a fresh R session via callr), NOT `devtools::load_all()` source.
  # If you change an endpoint/client and these tests behave oddly (e.g. a new
  # endpoint 404s), reinstall the package first: `R CMD INSTALL .` or
  # `devtools::install()`. See `run_codeminer_api()` for details.
  bg <- run_codeminer_api(
    host = "127.0.0.1",
    port = 8891,
    background = TRUE,
    quiet = TRUE
  )

  withr::defer({
    if (!is.null(bg) && bg$is_alive()) {
      bg$kill()
    }
  })

  Sys.sleep(2)

  if (!bg$is_alive()) {
    fail(sprintf(
      "Background process failed. Stderr: %s",
      bg$read_all_error()
    ))
  }

  # Set client API URL
  withr::local_options(codeminer.api.url = "http://127.0.0.1:8891")

  # Helper to compare client and direct results as character columns
  expect_equal_results <- function(client_result, direct_result) {
    expect_equal(
      purrr::map_df(client_result, as.character),
      purrr::map_df(direct_result, as.character)
    )
  }

  # ---- DESCRIPTION() -----------

  client_result <- DESCRIPTION(pattern = "asthma", type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::DESCRIPTION(
    pattern = "asthma",
    type = "ICD-10"
  ) |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # ---- CODES() -----------

  # Single code
  client_result <- CODES("J45", type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::CODES("J45", type = "ICD-10") |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # Vector of codes
  client_result <- CODES("J45", "E11", type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::CODES("J45", "E11", type = "ICD-10") |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # ---- CODES_LIKE() -----------

  client_result <- CODES_LIKE(pattern = "^J45", type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::CODES_LIKE(pattern = "^J45", type = "ICD-10") |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # ---- CHILDREN() -----------

  client_result <- CHILDREN("J45", type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::CHILDREN("J45", type = "ICD-10") |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # ---- N_CHILDREN() -----------

  client_result <- N_CHILDREN("J45", depth = 1, type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::N_CHILDREN("J45", depth = 1, type = "ICD-10") |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # ---- PARENTS() -----------

  client_result <- PARENTS("J450", type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::PARENTS("J450", type = "ICD-10") |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # ---- N_PARENTS() -----------

  client_result <- N_PARENTS("J450", depth = 1, type = "ICD-10") |>
    suppressMessages()
  direct_result <- codeminer::N_PARENTS("J450", depth = 1, type = "ICD-10") |>
    suppressMessages()

  expect_equal_results(client_result, direct_result)

  # ---- ATTRIBUTES_FOR() -----------
  # Type-dimension functions need a multi-type relationship table (`api_multi`,
  # set up in setup.R); they are not applicable to purely hierarchical systems.

  client_result <- ATTRIBUTES_FOR("disorder", type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()
  direct_result <- codeminer::ATTRIBUTES_FOR("disorder", type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal_results(client_result, direct_result)

  # ---- HAS_ATTRIBUTES() -----------

  client_result <- HAS_ATTRIBUTES("finding", type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()
  direct_result <- codeminer::HAS_ATTRIBUTES("finding", type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal_results(client_result, direct_result)

  # ---- RELATIONSHIP_TYPES_FROM() -----------

  client_result <- RELATIONSHIP_TYPES_FROM("disorder", type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()
  direct_result <- codeminer::RELATIONSHIP_TYPES_FROM(
    "disorder",
    type = "api_multi"
  ) |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal_results(client_result, direct_result)

  # ---- RELATIONSHIP_TYPES_TO() -----------

  client_result <- RELATIONSHIP_TYPES_TO("finding", type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()
  direct_result <- codeminer::RELATIONSHIP_TYPES_TO(
    "finding",
    type = "api_multi"
  ) |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal_results(client_result, direct_result)

  # ---- RELATIONSHIP_TYPES() -----------

  client_result <- RELATIONSHIP_TYPES(type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()
  direct_result <- codeminer::RELATIONSHIP_TYPES(type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal_results(client_result, direct_result)

  # With a description pattern
  client_result <- RELATIONSHIP_TYPES("finding site", type = "api_multi") |>
    suppressMessages() |>
    suppressWarnings()
  direct_result <- codeminer::RELATIONSHIP_TYPES(
    "finding site",
    type = "api_multi"
  ) |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal_results(client_result, direct_result)

  # ---- MAP() -----------

  client_result <- MAP("J45", from = "ICD-10", to = "ICD-9") |>
    suppressMessages() |>
    suppressWarnings()
  direct_result <- codeminer::MAP("J45", from = "ICD-10", to = "ICD-9") |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal_results(client_result, direct_result)

  # ---- get_relationship_tree() -----------

  client_tree <- get_relationship_tree("J45", type = "ICD-10") |>
    suppressMessages() |>
    suppressWarnings()
  direct_tree <- codeminer::get_relationship_tree("J45", type = "ICD-10") |>
    suppressMessages() |>
    suppressWarnings()

  expect_equal(names(client_tree), names(direct_tree))
  expect_equal_results(client_tree$nodes, direct_tree$nodes)
  expect_equal_results(client_tree$edges, direct_tree$edges)

  # Over-limit abort propagates with the same condition class chain as the
  # native codeminer error, so user error-handling code works against either.
  client_err <- rlang::catch_cnd(
    get_relationship_tree(c("J45", "E11"), type = "ICD-10", max_codes = 1) |>
      suppressMessages() |>
      suppressWarnings(),
    classes = "error"
  )
  direct_err <- rlang::catch_cnd(
    codeminer::get_relationship_tree(
      c("J45", "E11"),
      type = "ICD-10",
      max_codes = 1
    ) |>
      suppressMessages() |>
      suppressWarnings(),
    classes = "error"
  )

  expect_s3_class(client_err, "codeminer_max_tree_codes_exceeded")
  expect_s3_class(client_err, "codeminer_error")
  expect_equal(class(client_err), class(direct_err))

  # ---- type-dimension functions error on a hierarchy-only type --------------
  # The server-side abort must propagate to the client with its class chain.
  client_err <- rlang::catch_cnd(
    RELATIONSHIP_TYPES_FROM("E10", type = "ICD-10") |>
      suppressMessages() |>
      suppressWarnings(),
    classes = "error"
  )
  direct_err <- rlang::catch_cnd(
    codeminer::RELATIONSHIP_TYPES_FROM("E10", type = "ICD-10") |>
      suppressMessages() |>
      suppressWarnings(),
    classes = "error"
  )

  expect_s3_class(client_err, "codeminer_no_relationship_types")
  expect_s3_class(client_err, "codeminer_error")
  expect_equal(class(client_err), class(direct_err))

  # ---- get_codeminer_metadata() -----------

  # All metadata
  client_meta <- get_codeminer_metadata()
  direct_meta <- codeminer::get_codeminer_metadata()

  expect_equal(names(client_meta), names(direct_meta))
  for (nm in names(direct_meta)) {
    expect_equal(
      purrr::map_df(client_meta[[nm]], as.character),
      purrr::map_df(direct_meta[[nm]], as.character)
    )
  }

  # A purely hierarchical relationship table has NA type fields. These must
  # survive the JSON round-trip as NA (serialised as `null`, not dropped).
  icd10_rel <- client_meta$relationship[
    client_meta$relationship$code_type == "ICD-10",
  ]
  expect_true(is.na(icd10_rel$type_col))
  expect_true(is.na(icd10_rel$child_parent_relationship_code))

  # Single type
  client_lookup <- get_codeminer_metadata("lookup")
  direct_lookup <- codeminer::get_codeminer_metadata("lookup")

  expect_equal(
    purrr::map_df(client_lookup, as.character),
    purrr::map_df(direct_lookup, as.character)
  )

  # ---- Options -----------

  # Unset: the server reports the missing type
  withr::local_options(codeminer.code_type = NULL)
  expect_error(DESCRIPTION("asthma"), "is required", class = "codeminer_error")

  # Set: drives the client without an explicit type
  withr::local_options(codeminer.code_type = "ICD-10")
  expect_equal_results(
    DESCRIPTION("asthma") |> suppressMessages(),
    codeminer::DESCRIPTION("asthma", type = "ICD-10") |> suppressMessages()
  )

  # Bad value: rejected by the server, naming the value and the valid types
  withr::local_options(codeminer.code_type = "ICD10")
  bad_type <- expect_error(DESCRIPTION("asthma"), class = "codeminer_error")
  expect_match(conditionMessage(bad_type), "ICD10", fixed = TRUE)
  expect_match(conditionMessage(bad_type), "Available code types")

  withr::local_options(codeminer.code_type = "ICD-10")
  withr::local_options(codeminer.lookup_version = "no-such-version")
  # The client session's own codeminer also warns that the version is not
  # registered; the server's error is what this checks.
  bad_version <- expect_error(
    suppressWarnings(DESCRIPTION("asthma")),
    class = "codeminer_error"
  )
  expect_match(conditionMessage(bad_version), "no-such-version", fixed = TRUE)

  # ---- codeminer.*_version per code type -----------

  # Unset: "latest" is v9 on both sides
  withr::local_options(codeminer.lookup_version = NULL)
  expect_setequal(
    suppressMessages(CODES("all", type = "api_ver"))$code,
    c("NEW1", "NEW2")
  )

  # A named option selects v0 for api_ver only, over the API and locally
  withr::local_options(codeminer.lookup_version = c(api_ver = "v0"))
  over_api <- suppressMessages(CODES("all", type = "api_ver"))
  expect_setequal(over_api$code, c("OLD1", "OLD2"))
  expect_equal_results(
    over_api,
    codeminer::CODES("all", type = "api_ver") |> suppressMessages()
  )
  expect_equal_results(
    over_api,
    codeminer::CODES("all", type = "api_ver", lookup_version = "v0") |>
      suppressMessages()
  )
  expect_setequal(
    suppressMessages(CODES("J45", type = "ICD-10"))$code,
    "J45"
  )

  # An explicit version wins over the option
  expect_setequal(
    suppressMessages(CODES(
      "all",
      type = "api_ver",
      lookup_version = "v9"
    ))$code,
    c("NEW1", "NEW2")
  )
  withr::local_options(codeminer.lookup_version = NULL)

  # ---- codeminer.col_filters -----------

  # The option reaches the server as the request's col_filters
  withr::local_options(codeminer.lookup_version = NULL)
  withr::local_options(codeminer.col_filters = NA)
  expect_equal_results(
    CODES("J45") |> suppressMessages(),
    codeminer::CODES("J45", type = "ICD-10", col_filters = NA) |>
      suppressMessages()
  )

  # A bad value is rejected by the server, as the argument would be
  withr::local_options(codeminer.col_filters = list(relationshp = list()))
  expect_error(CODES("J45"), class = "codeminer_col_filters_invalid")

  # An explicit argument still wins over the option. The direct call runs
  # without the (bad) option, since codeminer reads it too.
  client_default <- CODES("J45", col_filters = "default") |> suppressMessages()
  withr::local_options(codeminer.col_filters = NULL)
  expect_equal_results(
    client_default,
    codeminer::CODES("J45", type = "ICD-10") |> suppressMessages()
  )

  bg$kill()
})

test_that("messages propagate identically", {
  skip_on_cran()

  # --- Build API router manually, including condition test endpoint ---
  pr <- create_codeminer_api()
  pr <- add_condition_test_endpoint(pr)

  # --- Start API in background ---
  bg <- callr::r_bg(
    func = function(pr = pr) {
      plumber::pr_run(
        pr = pr,
        host = "127.0.0.1",
        port = 8893,
        quiet = TRUE
      )
    },
    args = list(
      pr = pr
    ),
    env = c(
      callr::rcmd_safe_env(),
      CODEMINER_DB_PATH = Sys.getenv("CODEMINER_DB_PATH")
    ),
    supervise = TRUE
  )

  # Ensure cleanup
  withr::defer({
    if (bg$is_alive()) bg$kill()
  })

  # --- Wait for server ---
  api_up <- FALSE
  for (i in 1:20) {
    # up to ~4 seconds
    Sys.sleep(0.2)
    try(
      {
        httr2::request("http://127.0.0.1:8893/health") |>
          httr2::req_timeout(0.5) |>
          httr2::req_perform()
        api_up <- TRUE
        break
      },
      silent = TRUE
    )
  }
  if (!api_up) {
    fail("Failed to start API on port 8893")
  }

  withr::local_options(codeminer.api.url = "http://127.0.0.1:8893")

  # --- Capture backend output directly from codeminer ---
  backend_msgs <- capture_messages({
    backend_res <- test_conditions(
      error = FALSE,
      message_class = "codeminer_message",
      warning_class = "codeminer_warning"
    )
  }) |>
    suppressWarnings()

  # --- Capture output through the API ---
  api_msgs <- capture_messages({
    client_res <- test_conditions(
      error = FALSE,
      message_class = "codeminer_message",
      warning_class = "codeminer_warning"
    )
  }) |>
    suppressWarnings()

  # ----- Error raised ----------

  # Check error

  errors_server <- expect_error(
    conditions_test(
      error = TRUE,
      message_class = "codeminer_message",
      warning_class = "codeminer_warning",
      error_class = "codeminer_error"
    ) |>
      suppressWarnings() |>
      suppressMessages()
  )

  errors_client <- expect_error(
    test_conditions(
      error = TRUE,
      message_class = "codeminer_message",
      warning_class = "codeminer_warning",
      error_class = "codeminer_error"
    ) |>
      suppressWarnings() |>
      suppressMessages()
  )

  expect_identical(
    conditionMessage(errors_server),
    conditionMessage(errors_client)
  )

  # Check warning

  warnings_server <- conditions_test(
    error = TRUE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressMessages() |>
    expect_warning() |>
    expect_warning()

  warnings_client <- test_conditions(
    error = TRUE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressMessages() |>
    expect_warning() |>
    expect_warning()

  expect_identical(
    conditionMessage(warnings_server),
    conditionMessage(warnings_client)
  )

  # Check message

  messagess_server <- conditions_test(
    error = TRUE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressWarnings() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message()

  messagess_client <- test_conditions(
    error = TRUE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressWarnings() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message()

  expect_identical(
    conditionMessage(messagess_server),
    conditionMessage(messagess_client)
  )

  # ----- No error raised ----------

  # Check warning

  warnings_server <- conditions_test(
    error = FALSE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressMessages() |>
    expect_warning() |>
    expect_warning()

  warnings_client <- test_conditions(
    error = FALSE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressMessages() |>
    expect_warning() |>
    expect_warning()

  expect_identical(
    conditionMessage(warnings_server),
    conditionMessage(warnings_client)
  )

  # Check message

  messagess_server <- conditions_test(
    error = FALSE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressWarnings() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message()

  messagess_client <- test_conditions(
    error = FALSE,
    message_class = "codeminer_message",
    warning_class = "codeminer_warning",
    error_class = "codeminer_error"
  ) |>
    try(silent = TRUE) |>
    suppressWarnings() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message() |>
    expect_message()

  expect_identical(
    conditionMessage(messagess_server),
    conditionMessage(messagess_client)
  )

  # ----- Structured warnings round-trip like errors -----------------
  # A subclassed codeminer warning must reach the client with the same class
  # chain and structured data fields as a direct codeminer call, mirroring how
  # errors already round-trip.
  # warning_class = "none" suppresses the two generic codeminer warnings so the
  # structured codeminer_missing_codes warning is the only one replayed.
  client_warn <- rlang::catch_cnd(
    test_conditions(
      error = FALSE,
      message_class = "none",
      warning_class = "none",
      structured_warning = TRUE
    ) |>
      suppressMessages(),
    classes = "codeminer_missing_codes"
  )

  expect_s3_class(client_warn, "codeminer_missing_codes")
  expect_s3_class(client_warn, "codeminer_warning")
  expect_s3_class(client_warn, "warning")
  # structured data field survives the JSON round-trip
  expect_identical(client_warn$missing_codes, c("ZZ9", "YY8"))
  expect_identical(client_warn$table_type, "lookup")

  # ----- Base R warnings remain ignored -----------------------------
  # warning_class = "none" emits plain warning()s server-side; these are never
  # captured, so nothing is replayed on the client.
  expect_no_warning(
    test_conditions(
      error = FALSE,
      message_class = "none",
      warning_class = "none"
    ) |>
      suppressMessages()
  )
})

test_that("Large integer values are read as type character", {
  skip(
    message = paste0(
      "To do - test that large integer values are read as",
      "type character e.g. `100000000000000000000001`"
    )
  )
})
