#' Choose table versions and column filters for API queries in an app
#'
#' Opens [codeminer::codeminer_config_app()] with the tables the API serves,
#' read from its `/metadata` endpoint, and the API's host in the header.
#' Settings files saved from the app record the API's host and the build of
#' the database it serves (see [get_database_description()]). The
#' app sets the `codeminer.lookup_version`, `codeminer.relationship_version`,
#' `codeminer.map_version` and `codeminer.col_filters` options, which the
#' client functions read, so its choices apply to every later query in the
#' session.
#'
#' See [codeminer::codeminer_config_app()] for what the app shows and how to
#' use it. Run it from the console of the R session you want to configure.
#' Requires the shiny package.
#'
#' @param launch If `TRUE` (the default in an interactive session), run the
#'   app. If `FALSE`, return it without running it.
#' @param auth Authentication strategy (see [auth_strategies]). Defaults to
#'   [auth_current()].
#' @return As for [codeminer::codeminer_config_app()]: when `launch` is
#'   `TRUE`, the `options()` call for the session's settings as a string,
#'   invisibly; otherwise the app.
#' @examples
#' \dontrun{
#' options(codeminer.api.url = "https://example.org/api")
#' codeminer_config_app()
#' }
#' @export
codeminer_config_app <- function(
  launch = interactive(),
  auth = auth_current()
) {
  rlang::check_installed("shiny", reason = "to run the configuration app.")
  if (!"database" %in% names(formals(codeminer::codeminer_config_app))) {
    cli::cli_abort(c(
      "The installed codeminer is too old to configure API queries.",
      "i" = "Update it with {.code pak::pak(\"codeminer-io/codeminer\")}."
    ))
  }
  codeminer::codeminer_config_app(
    metadata = api_table_metadata(auth),
    source = api_source_label(),
    database = get_database_description(auth = auth),
    launch = launch
  )
}
