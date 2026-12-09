test_that("codeminer_config_app() builds the app from the API's metadata", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("callr")
  skip_if_offline()
  skip_if_not(
    "database" %in% names(formals(codeminer::codeminer_config_app)),
    "codeminer is too old for codeminer_config_app(database = )"
  )

  # Database is set up by tests/testthat/setup.R. The background server runs
  # the *installed* codeminer.api (see test-client-integration.R).
  bg <- run_codeminer_api(
    host = "127.0.0.1",
    port = 8893,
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
    fail(sprintf("Background process failed. Stderr: %s", bg$read_all_error()))
  }
  withr::local_options(
    codeminer.api.url = "http://127.0.0.1:8893",
    codeminer.lookup_version = NULL,
    codeminer.relationship_version = NULL,
    codeminer.map_version = NULL,
    codeminer.col_filters = NULL
  )

  # The column-filter specifications arrive as the JSON strings the database
  # stores, so the app can read them
  client <- suppressMessages(get_codeminer_metadata(
    type = c("lookup", "mapping", "relationship")
  ))
  direct <- codeminer::get_codeminer_metadata()
  expect_identical(
    as.character(client$mapping$col_filters),
    as.character(direct$mapping$col_filters)
  )

  app <- codeminer_config_app(launch = FALSE)
  expect_s3_class(app, "shiny.appobj")

  shiny::testServer(app, {
    session$flushReact()
    # Every table's filters are spelled out, read from the API's metadata
    expect_match(
      output$session_command,
      "\"Read v3 > ICD-10\" = list(",
      fixed = TRUE
    )
    expect_match(output$options_command, "^# Nothing to set")

    # Saved files record the API's host and the build of its database
    saved <- codeminer::read_codeminer_settings(output$save)
    expect_identical(saved$provenance$source, "127.0.0.1:8893")
    expect_identical(
      saved$provenance$database,
      codeminer::get_database_description()
    )

    # Applying sets the options the client functions read
    session$setInputs(reset_defaults = 1)
    session$setInputs(apply = 1)
    expect_null(getOption("codeminer.col_filters"))
    expect_null(getOption("codeminer.lookup_version"))
  })
})
