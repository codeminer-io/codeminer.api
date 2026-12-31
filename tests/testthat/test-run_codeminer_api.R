test_that("validate_codeminer_db_path errors when env var not set", {
  # Temporarily unset CODEMINER_DB_PATH
  withr::local_envvar(CODEMINER_DB_PATH = NA)

  # Should error about missing env var
  expect_error(
    codeminer.api:::validate_codeminer_db_path(),
    "CODEMINER_DB_PATH.*not set"
  )
})

test_that("validate_codeminer_db_path errors when file doesn't exist", {
  # Set to non-existent file
  withr::local_envvar(CODEMINER_DB_PATH = "/nonexistent/path/to/db.duckdb")

  # Should error about missing file
  expect_error(
    codeminer.api:::validate_codeminer_db_path(),
    "Database file not found"
  )
})

test_that("validate_codeminer_db_path returns path when valid", {
  # Uses the dummy database from setup.R
  # Should return the path invisibly
  result <- codeminer.api:::validate_codeminer_db_path()
  expect_equal(result, Sys.getenv("CODEMINER_DB_PATH"))
})

test_that("run_codeminer_api_foreground validates CODEMINER_DB_PATH", {
  # Temporarily unset CODEMINER_DB_PATH
  withr::local_envvar(CODEMINER_DB_PATH = NA)

  # Should error about missing env var
  expect_error(
    codeminer.api:::run_codeminer_api_foreground(quiet = TRUE),
    "CODEMINER_DB_PATH.*not set"
  )
})

test_that("run_codeminer_api_foreground validates database file exists", {
  # Set to non-existent file
  withr::local_envvar(CODEMINER_DB_PATH = "/nonexistent/path/to/db.duckdb")

  # Should error about missing file
  expect_error(
    codeminer.api:::run_codeminer_api_foreground(quiet = TRUE),
    "Database file not found"
  )
})

# A stand-in for a callr process handle
fake_process <- function(alive = TRUE, stderr = "boom {not cli}") {
  state <- new.env()
  state$alive <- alive
  state$killed <- FALSE
  list(
    is_alive = function() state$alive,
    kill = function() {
      state$alive <- FALSE
      state$killed <- TRUE
    },
    read_all_error = function() stderr,
    state = state
  )
}

test_that("wait_for_api() reports a server that died, with its output", {
  bg <- fake_process(alive = FALSE)
  expect_error(
    wait_for_api(bg, "http://127.0.0.1:1", timeout = 5),
    "stopped before it was ready"
  )
  expect_error(
    wait_for_api(bg, "http://127.0.0.1:1", timeout = 5),
    "boom {not cli}",
    fixed = TRUE
  )
})

test_that("wait_for_api() gives up after the timeout and stops the server", {
  bg <- fake_process()
  expect_error(
    wait_for_api(bg, "http://127.0.0.1:1", timeout = 0.3, interval = 0.1),
    "did not answer within 0.3 seconds"
  )
  expect_true(bg$state$killed)
})

test_that("wait_for_api() checks its timeout", {
  expect_error(
    wait_for_api(fake_process(), "http://127.0.0.1:1", timeout = "soon"),
    "must be a single number"
  )
})

test_that("local_api_url() reaches a server listening on every interface", {
  expect_identical(local_api_url("0.0.0.0", 8000), "http://127.0.0.1:8000")
  expect_identical(local_api_url("127.0.0.1", 9000), "http://127.0.0.1:9000")
})

test_that("run_codeminer_api(background = TRUE) returns once ready", {
  skip_on_cran()
  skip_if_not_installed("callr")

  bg <- run_codeminer_api(port = 8896, background = TRUE, quiet = TRUE)
  withr::defer(if (bg$is_alive()) bg$kill())
  withr::defer(options(codeminer.api.url = NULL))

  # No wait: the server answers straight away
  resp <- httr2::req_perform(httr2::request("http://127.0.0.1:8896/health"))
  expect_identical(httr2::resp_status(resp), 200L)
})

test_that("server_output() reads the log file of a server that has one", {
  log_file <- withr::local_tempfile(fileext = ".log")
  writeLines(c("first line", "second line"), log_file)
  bg <- list(
    get_error_file = function() log_file,
    read_all_error = function() stop("the log is in a file")
  )
  expect_equal(server_output(bg), "first line\nsecond line")

  piped <- list(
    get_error_file = function() "|",
    read_all_error = function() "from the handle"
  )
  expect_equal(server_output(piped), "from the handle")
})

test_that("run_codeminer_api() refuses a log file in foreground mode", {
  expect_error(
    run_codeminer_api(log_file = tempfile()),
    "is for background mode"
  )
  expect_error(
    run_codeminer_api(background = TRUE, log_file = c("a", "b")),
    "must be a single file path"
  )
})
