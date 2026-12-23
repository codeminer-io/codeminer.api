test_that("api_source_label() keeps only the host and port", {
  expect_identical(
    api_source_label("https://user:secret@example.org:8443/api?key=1"),
    "example.org:8443"
  )
  expect_identical(api_source_label("https://example.org/api"), "example.org")
  expect_identical(
    api_source_label("http://127.0.0.1:8000"),
    "127.0.0.1:8000"
  )
})

test_that("the /database handler describes the database build", {
  skip_if_not_installed("later")
  # Run the handler in this process, where the dev source is loaded
  old_plan <- future::plan(future::sequential)
  withr::defer(future::plan(old_plan))

  pr <- plumber::pr()
  add_database_endpoint(pr)
  handler <- pr$routes$database$getFunc()
  res <- new.env()
  body <- resolve_promise(handler(req = list(), res = res))

  expect_null(body$error)
  database <- body$result
  expect_type(database, "list")
  expect_true(all(
    names(database) %in%
      c(
        "built_at",
        "schema_version",
        "built_with_codeminer_version",
        "built_with_sha"
      )
  ))
  # The dummy database is stamped when it is built
  expect_true(rlang::is_string(database$built_at))
  expect_true(rlang::is_string(database$schema_version))
  expect_identical(database, codeminer::get_database_description())
})

test_that("settings files round-trip through the API", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_offline()

  # Database is set up by tests/testthat/setup.R. The background server runs
  # the *installed* codeminer.api (see test-client-integration.R).
  bg <- run_codeminer_api(
    host = "127.0.0.1",
    port = 8894,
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
    codeminer.api.url = "http://127.0.0.1:8894",
    codeminer.lookup_version = c(api_ver = "v0"),
    codeminer.relationship_version = NULL,
    codeminer.map_version = NULL,
    codeminer.col_filters = NULL
  )

  database <- get_database_description()
  expect_true(rlang::is_string(database$built_at))

  path <- withr::local_tempfile(fileext = ".json")
  suppressMessages(write_codeminer_settings(path, description = "API test"))
  settings <- read_codeminer_settings(path)
  expect_s3_class(settings, "codeminer_settings")
  expect_identical(settings$description, "API test")
  expect_identical(settings$provenance$source, "127.0.0.1:8894")
  # Writers sort keys, so compare regardless of order
  expect_mapequal(settings$provenance$database, database)
  expect_identical(settings$changes$lookup_version, c(api_ver = "v0"))
  expect_identical(settings$full$lookup_version[["api_ver"]], "v0")

  # Using the file replaces all four options
  options(
    codeminer.lookup_version = NULL,
    codeminer.col_filters = list(lookup = list("ICD-10" = NA))
  )
  old <- suppressMessages(use_codeminer_settings(path))
  expect_identical(getOption("codeminer.lookup_version"), c(api_ver = "v0"))
  expect_null(getOption("codeminer.col_filters"))
  expect_null(old$codeminer.lookup_version)

  # Every table as the file was written
  options(codeminer.lookup_version = NULL)
  suppressMessages(use_codeminer_settings(path, apply = "full"))
  expect_identical(
    getOption("codeminer.lookup_version")[["api_ver"]],
    "v0"
  )
  expect_error(use_codeminer_settings(path, apply = "pinned"), "must be one of")
  suppressMessages(use_codeminer_settings(path))

  # ...and the client functions read them
  expect_identical(
    suppressMessages(CODES("OLD1", type = "api_ver"))$code,
    "OLD1"
  )

  # A file written against another build says so
  json <- jsonlite::read_json(path)
  json$provenance$database$built_at <- "2000-01-01T00:00:00Z"
  other <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(json, other, auto_unbox = TRUE, null = "null")
  expect_message(use_codeminer_settings(other), "2000-01-01T00:00:00Z")

  # A version the API does not serve warns, or errors when strict
  options(codeminer.lookup_version = c(api_ver = "v404"))
  unknown <- withr::local_tempfile(fileext = ".json")
  # This session also has the database open locally, which warns on writing
  suppressWarnings(suppressMessages(write_codeminer_settings(unknown)))
  options(codeminer.lookup_version = NULL)
  expect_warning(
    suppressMessages(use_codeminer_settings(unknown)),
    "v404"
  )
  options(codeminer.lookup_version = NULL)
  expect_error(
    suppressMessages(use_codeminer_settings(unknown, strict = TRUE)),
    class = "codeminer_error"
  )
  expect_null(getOption("codeminer.lookup_version"))
})

test_that("use_codeminer_settings() refuses a bad file before any request", {
  withr::local_options(codeminer.api.url = "http://127.0.0.1:1")
  missing <- withr::local_tempfile(fileext = ".json")
  expect_error(
    use_codeminer_settings(missing),
    class = "codeminer_settings_invalid"
  )
})
