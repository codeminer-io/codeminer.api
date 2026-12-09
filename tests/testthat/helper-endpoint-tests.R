# Resolves a promise synchronously for tests. codeminer_handler_factory()'s
# wrapper returns a promise (see endpoint_helpers.R), so tests that call it
# directly (rather than through a running plumber server, which pumps the
# event loop itself) need this to get the resolved value.
resolve_promise <- function(p, timeout = 10) {
  resolved <- FALSE
  value <- NULL
  err <- NULL

  promises::then(
    p,
    onFulfilled = function(x) {
      value <<- x
      resolved <<- TRUE
    },
    onRejected = function(e) {
      err <<- e
      resolved <<- TRUE
    }
  )

  start <- Sys.time()
  while (!resolved) {
    if (as.numeric(Sys.time() - start, units = "secs") > timeout) {
      stop("resolve_promise() timed out waiting for the promise to settle")
    }
    later::run_now(timeout = 0.1)
  }

  if (!is.null(err)) {
    stop(err)
  }
  value
}

# Helper function to test endpoint addition
test_endpoint_addition <- function(
  endpoint_function,
  endpoint_name,
  expected_path
) {
  testthat::test_that(
    cli::format_inline(
      "{endpoint_name} adds endpoint to router and returns modified router"
    ),
    {
      # Create a mock plumber router
      pr <- plumber::pr()

      # Add endpoint
      pr_modified <- endpoint_function(pr)

      # Check that we got a router back
      testthat::expect_s3_class(pr_modified, "Plumber")

      # Check that the endpoint was added
      routes <- pr_modified$routes
      testthat::expect_true(length(routes) > 0)

      # Check that the specific endpoint path exists
      paths <- vapply(routes, function(route) route$path, character(1))
      testthat::expect_true(
        expected_path %in% paths
      )

      # Should be the same object (modified in place and returned)
      testthat::expect_identical(pr, pr_modified)
    }
  )
}
