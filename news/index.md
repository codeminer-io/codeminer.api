# Changelog

## codeminer.api (development version)

- [`run_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/run_codeminer_api.md)
  gains `log_file`. In background mode it writes the server’s log to
  that file, so the whole log can be read at any time and is kept after
  the server stops. Without it the log is read through the handle’s
  `$read_error()`, which returns each line only once. An existing file
  is replaced when the server starts. Error lines in the log now start
  with the time
  ([\#44](https://github.com/codeminer-io/codeminer.api/issues/44)).

- Any other unexpected error (status 500, error type `Backend Error`)
  now sends the client a general message and a reference, as DuckDB
  errors do. Its own message, which can hold file paths, is written only
  to the server log, with the same reference.
  [`vignette("developer-guide")`](https://codeminer-io.github.io/codeminer.api/articles/developer-guide.md)
  says where the log is
  ([\#40](https://github.com/codeminer-io/codeminer.api/issues/40)).

- Conditions about the database itself (class
  `codeminer_database_condition` in `codeminer`) are now kept on the
  server. The “Using database at …” message is no longer sent to
  clients; the server prints the path once when it starts. An error
  about the database, such as an unsupported schema version, returns
  status 500 where it returned 422, with error type
  `codeminer_database_condition`, a general message and a reference. Its
  own message, which holds the database’s path, is written only to the
  server log, with the same reference. Needs a `codeminer` that has the
  class; with an earlier one these conditions are sent as before
  ([\#40](https://github.com/codeminer-io/codeminer.api/issues/40)).

- [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
  takes `apply` in place of `pinned`, following `codeminer`:
  `apply = "changes"` (the default) applies what the file’s author
  changed, and `apply = "full"` applies every table as it was when the
  file was written. A settings file’s two sets of settings are named
  `changes` and `full`, in the file and in what
  [`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.html)
  returns. Needs a `codeminer` that has `apply`.

- An error raised by DuckDB (duckdb 1.5.6 or later) now has its own
  response. The status is still 500, but the error type is
  `duckdb_error_<type>` and `duckdb_error`, for example
  `duckdb_error_io` when a table file cannot be read, so the R client
  raises an error with those classes. The client is sent a general
  message and a reference; the DuckDB message, which can hold file paths
  and SQL, is written only to the server log, on one line with the same
  class and reference.

- The server log line for an unexpected error (status 500) is now
  written by the main process. It was written inside a worker process
  and never reached the server’s log.

- `GET /metadata` and
  [`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer.api/reference/get_codeminer_metadata.md)
  pass on the `is_latest` column that
  [`codeminer::get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.html)
  now returns: `TRUE` on the version of each table that is used when
  none is chosen. The client keeps it logical; it used to turn every
  column of a single-type result into text, which failed on a logical
  column.

- The package now has a documentation website,
  <https://codeminer-io.github.io/codeminer.api/>, built with pkgdown,
  and runs R CMD check, lint and formatting checks on GitHub Actions.

- Settings files work over the API.
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
  and
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
  wrap the functions of the same names in `codeminer`, taking the tables
  from the API’s metadata, so a file can be written, checked (including
  with `strict = TRUE`) and applied (including with `apply = "full"`)
  without a local database.
  [`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.html)
  is re-exported from `codeminer`. Files record the API’s host as their
  source, never its full URL.

- New `GET /database` endpoint and
  [`get_database_description()`](https://codeminer-io.github.io/codeminer.api/reference/get_database_description.md)
  client function, describing the build of the database the API serves
  (`built_at`, `schema_version`, `built_with_codeminer_version`,
  `built_with_sha`). Settings files record it, so
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
  says when a file was written against another build.

- [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer.api/reference/codeminer_config_app.md)
  shows the API’s host in its header, rather than its full URL, which
  also becomes the source recorded in the settings files it saves. Those
  files also record the build of the API’s database.

- `run_codeminer_api(background = TRUE)` now waits until the server
  answers its `/health` endpoint before returning, rather than for half
  a second, so queries can follow straight away. A new `timeout`
  argument (60 seconds by default) bounds the wait; if the server dies
  or does not answer in time, the process is stopped and the error
  includes its output.

- Client functions now default their arguments from the same R options
  as `codeminer`, so one set of options drives both packages:
  `codeminer.code_type`, `codeminer.lookup_version`,
  `codeminer.relationship_version`, `codeminer.map_version`,
  `codeminer.map_from` and `codeminer.map_to`. Explicit arguments still
  take priority, and nothing changes when these options are unset.

- Client functions also default `col_filters` from the
  `codeminer.col_filters` option, so a script can set
  `options(codeminer.col_filters = list(relationship = list("SNOMED CT" = NA)))`
  once instead of passing it on every call. `NA` turns filtering off
  (`NULL` unsets the option), explicit arguments still take priority,
  and requests are unchanged when the option is unset. A value left in
  `.Rprofile` from the pre-2026 flat form of this option is now sent to
  the server and rejected.

- The version options accept a named vector keyed by code type (or
  `"from > to"`), e.g.
  `options(codeminer.lookup_version = c("SNOMED CT" = "uk_sct2mo_43.1.0"))`,
  as well as a single string. Client functions resolve `"latest"`
  through
  [`codeminer::option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html)
  after the code type is known, so the same setting drives both
  packages; requests are unchanged when the options are unset.

- The hierarchy and attribute functions gain `max_nodes`, defaulting
  from `codeminer.max_traversal_nodes` (20000) as in `codeminer`, and
  [`get_relationship_tree()`](https://codeminer-io.github.io/codeminer.api/reference/get_relationship_tree.md)’s
  `max_codes` defaults from `codeminer.max_tree_codes` (10000). Requests
  now carry `max_nodes`, which the server already accepted.

- The API URL falls back to the `CODEMINER_BASE_URL` environment
  variable when `codeminer.api.url` is unset, then to
  `http://127.0.0.1:8000`. The package no longer pre-sets the option on
  load.

- [`with_type()`](https://codeminer-io.github.io/codeminer/reference/with_type.html)
  and
  [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.html)
  are re-exported from `codeminer` (\>= 0.2.0), where they set the
  `codeminer.*` options for the duration of an expression, so both now
  work over the API.
