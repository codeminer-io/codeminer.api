#' Save and load query settings for API queries
#'
#' Settings files hold the `codeminer.lookup_version`,
#' `codeminer.relationship_version`, `codeminer.map_version` and
#' `codeminer.col_filters` options, which the client functions read. These
#' wrap the functions of the same names in codeminer so they work against
#' the API: the tables are read from its `/metadata` endpoint and the
#' database build from its `/database` endpoint, in place of a local
#' database.
#'
#' * `write_codeminer_settings()` saves the session's settings. The file's
#'   provenance records the API's host (never its full URL) as the source,
#'   and the build of the database it serves.
#' * `read_codeminer_settings()` reads and checks a file without changing the
#'   session. It needs no database, so it is codeminer's own, re-exported.
#' * `use_codeminer_settings()` sets the options from a file, checking it
#'   against the API's tables and reporting when the file was written against
#'   another build of the database.
#'
#' The files are the same as codeminer writes, so a file written against the
#' API can be used with a local database and the other way round. See
#' [codeminer::write_codeminer_settings()] for the format, what `apply` and
#' `strict` do, and `vignette("settings-files", package = "codeminer")`.
#'
#' @inheritParams codeminer::codeminer_settings_file
#' @param auth Authentication strategy (see [auth_strategies]). Defaults to
#'   [auth_current()].
#' @return `write_codeminer_settings()` returns `path` invisibly.
#'   `use_codeminer_settings()` returns the previous values of the four
#'   options invisibly, so `options(old)` restores them.
#' @seealso [codeminer_config_app()] saves and loads the same files in an
#'   app; [get_database_description()] for the build of the API's database.
#' @examples
#' \dontrun{
#' options(codeminer.api.url = "https://example.org/api")
#' write_codeminer_settings("settings.json")
#'
#' # In a recipe's setup block
#' use_codeminer_settings("settings.json")
#'
#' # Exactly as the file was written, whatever "latest" now means
#' use_codeminer_settings("settings.json", apply = "full")
#' }
#' @name settings_file
NULL

#' @rdname settings_file
#' @export
write_codeminer_settings <- function(
  path,
  overwrite = FALSE,
  description = NULL,
  auth = auth_current()
) {
  check_settings_support()
  codeminer::write_codeminer_settings(
    path,
    overwrite = overwrite,
    description = description,
    metadata = api_table_metadata(auth),
    source = api_source_label(),
    database = get_database_description(auth = auth)
  )
}

#' @rdname settings_file
#' @export
use_codeminer_settings <- function(
  x,
  apply = c("changes", "full"),
  strict = FALSE,
  auth = auth_current()
) {
  check_settings_support()
  apply <- rlang::arg_match(apply)
  # Read a path first, so a bad file is refused before any request
  if (rlang::is_string(x)) {
    x <- codeminer::read_codeminer_settings(x)
  }
  codeminer::use_codeminer_settings(
    x,
    apply = apply,
    strict = strict,
    metadata = api_table_metadata(auth),
    database = get_database_description(auth = auth)
  )
}

#' The API's table metadata, in the shape codeminer's apps and files take
#' @keywords internal
#' @noRd
api_table_metadata <- function(auth = auth_current()) {
  get_codeminer_metadata(
    type = c("lookup", "mapping", "relationship"),
    auth = auth
  )
}

#' A short label for the API, for settings files and the config app
#'
#' The host and any port of the API URL, without its scheme, credentials,
#' path or query.
#' @keywords internal
#' @noRd
api_source_label <- function(url = api_url()) {
  parsed <- httr2::url_parse(url)
  port <- parsed$port
  if (is.null(port) || is.na(port) || !nzchar(port)) {
    return(parsed$hostname)
  }
  paste0(parsed$hostname, ":", port)
}

check_settings_support <- function(call = rlang::caller_env()) {
  # `apply` came after settings files themselves
  supported <- "write_codeminer_settings" %in%
    getNamespaceExports("codeminer") &&
    "apply" %in% names(formals(codeminer::use_codeminer_settings))
  if (!supported) {
    cli::cli_abort(
      c(
        "The installed codeminer is too old for settings files.",
        "i" = "Update it with {.code pak::pak(\"codeminer-io/codeminer\")}."
      ),
      call = call
    )
  }
  invisible()
}
