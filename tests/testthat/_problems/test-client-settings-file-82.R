# Extracted from test-client-settings-file.R:82

# test -------------------------------------------------------------------------
skip_on_cran()
skip_if_not_installed("callr")
skip_if_offline()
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
expect_identical(settings$provenance$database, database)
