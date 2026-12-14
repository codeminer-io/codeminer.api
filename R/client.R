#' @inherit codeminer::DESCRIPTION
#' @param col_filters Column filter specification. Use `"default"` for
#'   the server's default filters, `NULL` for no filtering, or a
#'   table-keyed list — top-level names `lookup` / `relationship` /
#'   `mapping`, keyed by code type (or `"from > to"` pair for mappings),
#'   e.g. `list(lookup = list("SNOMED CT" = list(active_concept = "1")))`.
#'   Each table entry replaces that table's default filters wholesale and
#'   reaches every table the query touches (e.g. both the mapping table and
#'   the target lookup for [MAP()]). See `codeminer::CODES()` for full
#'   details of the accepted forms.
#'
#'   Defaults from the `codeminer.col_filters` option, which takes the same
#'   shapes, so one `options()` call in a script's setup applies a filter to
#'   every query; an explicit argument always wins. To turn filtering off
#'   through the option use `options(codeminer.col_filters = NA)` (`NULL`
#'   would unset the option).
#' @param .return_raw Logical. If `TRUE`, return raw httr2 response object.
#'   If `FALSE` (default), parse JSON and return as tibble.
#' @param auth Authentication strategy (see [auth_strategies]). Defaults to
#'   [auth_current()], which resolves to the session-wide setting from
#'   [auth_use()], falling back to env-var-driven defaults via
#'   [default_auth()]. See `vignette("authenticated-requests")`.
#'
#' @examples
#' \dontrun{
#' DESCRIPTION(pattern = "asthma", type = "icd10")
#' }
#'
#' @seealso [CODES()] for looking up specific codes, [check_api_connection()]
#'   for diagnostics
#' @export
DESCRIPTION <- function(
  pattern,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  ignore_case = TRUE,
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)

  body_params <- list(
    pattern = pattern,
    type = type,
    lookup_version = lookup_version,
    ignore_case = ignore_case,
    preferred_description_only = preferred_description_only,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/DESCRIPTION",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::CODES
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' CODES("J45", "E11", type = "icd10")
#' }
#'
#' @seealso [DESCRIPTION()] for searching by pattern,
#'   [check_api_connection()] for diagnostics
#' @export
CODES <- function(
  ...,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)

  body_params <- list(
    codes = collected$codes,
    type = type,
    lookup_version = lookup_version,
    preferred_description_only = preferred_description_only,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/CODES",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::CODES_LIKE
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' CODES_LIKE(pattern = "^J45", type = "icd10")
#' }
#'
#' @export
CODES_LIKE <- function(
  pattern,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)

  body_params <- list(
    pattern = pattern,
    type = type,
    lookup_version = lookup_version,
    preferred_description_only = preferred_description_only,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/CODES_LIKE",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::CHILDREN
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' CHILDREN("73211009", type = "sct")
#' }
#'
#' @export
CHILDREN <- function(
  ...,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  relationship_version = "latest",
  preferred_description_only = TRUE,
  max_nodes = getOption("codeminer.max_traversal_nodes", default = 20000L),
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  body_params <- list(
    codes = collected$codes,
    type = type,
    lookup_version = lookup_version,
    relationship_version = relationship_version,
    preferred_description_only = preferred_description_only,
    max_nodes = max_nodes,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/CHILDREN",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::N_CHILDREN
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' N_CHILDREN("73211009", depth = 2, type = "sct")
#' }
#'
#' @export
N_CHILDREN <- function(
  ...,
  depth = 1,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  relationship_version = "latest",
  preferred_description_only = TRUE,
  max_nodes = getOption("codeminer.max_traversal_nodes", default = 20000L),
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  # JSON has no Inf; send as string "Inf"
  depth_json <- if (is.infinite(depth)) "Inf" else depth

  body_params <- list(
    codes = collected$codes,
    depth = depth_json,
    type = type,
    lookup_version = lookup_version,
    relationship_version = relationship_version,
    preferred_description_only = preferred_description_only,
    max_nodes = max_nodes,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/N_CHILDREN",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::PARENTS
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' PARENTS("73211009", type = "sct")
#' }
#'
#' @export
PARENTS <- function(
  ...,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  relationship_version = "latest",
  preferred_description_only = TRUE,
  max_nodes = getOption("codeminer.max_traversal_nodes", default = 20000L),
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  body_params <- list(
    codes = collected$codes,
    type = type,
    lookup_version = lookup_version,
    relationship_version = relationship_version,
    preferred_description_only = preferred_description_only,
    max_nodes = max_nodes,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/PARENTS",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::N_PARENTS
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' N_PARENTS("73211009", depth = 2, type = "sct")
#' }
#'
#' @export
N_PARENTS <- function(
  ...,
  depth = 1,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  relationship_version = "latest",
  preferred_description_only = TRUE,
  max_nodes = getOption("codeminer.max_traversal_nodes", default = 20000L),
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  depth_json <- if (is.infinite(depth)) "Inf" else depth

  body_params <- list(
    codes = collected$codes,
    depth = depth_json,
    type = type,
    lookup_version = lookup_version,
    relationship_version = relationship_version,
    preferred_description_only = preferred_description_only,
    max_nodes = max_nodes,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/N_PARENTS",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::ATTRIBUTES_FOR
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' ATTRIBUTES_FOR("73211009", type = "sct")
#' }
#'
#' @export
ATTRIBUTES_FOR <- function(
  ...,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  relationship_version = "latest",
  relationship_types = NULL,
  preferred_description_only = TRUE,
  max_nodes = getOption("codeminer.max_traversal_nodes", default = 20000L),
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  # Normalise relationship_types: data frames/codelists -> character vector
  if (is.data.frame(relationship_types)) {
    relationship_types <- relationship_types$code
  }

  body_params <- list(
    codes = collected$codes,
    type = type,
    lookup_version = lookup_version,
    relationship_version = relationship_version,
    relationship_types = relationship_types,
    preferred_description_only = preferred_description_only,
    max_nodes = max_nodes,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/ATTRIBUTES_FOR",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::HAS_ATTRIBUTES
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' HAS_ATTRIBUTES("73211009", type = "sct")
#' }
#'
#' @export
HAS_ATTRIBUTES <- function(
  ...,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  relationship_version = "latest",
  relationship_types = NULL,
  preferred_description_only = TRUE,
  max_nodes = getOption("codeminer.max_traversal_nodes", default = 20000L),
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  if (is.data.frame(relationship_types)) {
    relationship_types <- relationship_types$code
  }

  body_params <- list(
    codes = collected$codes,
    type = type,
    lookup_version = lookup_version,
    relationship_version = relationship_version,
    relationship_types = relationship_types,
    preferred_description_only = preferred_description_only,
    max_nodes = max_nodes,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/HAS_ATTRIBUTES",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::RELATIONSHIP_TYPES_FROM
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' RELATIONSHIP_TYPES_FROM("73211009", type = "sct")
#' }
#'
#' @export
RELATIONSHIP_TYPES_FROM <- function(
  ...,
  type = getOption("codeminer.code_type"),
  relationship_version = "latest",
  lookup_version = "latest",
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  body_params <- list(
    codes = collected$codes,
    type = type,
    relationship_version = relationship_version,
    lookup_version = lookup_version,
    preferred_description_only = preferred_description_only,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/RELATIONSHIP_TYPES_FROM",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::RELATIONSHIP_TYPES_TO
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' RELATIONSHIP_TYPES_TO("73211009", type = "sct")
#' }
#'
#' @export
RELATIONSHIP_TYPES_TO <- function(
  ...,
  type = getOption("codeminer.code_type"),
  relationship_version = "latest",
  lookup_version = "latest",
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = type)
  type <- collected$code_type %||% type
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  body_params <- list(
    codes = collected$codes,
    type = type,
    relationship_version = relationship_version,
    lookup_version = lookup_version,
    preferred_description_only = preferred_description_only,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/RELATIONSHIP_TYPES_TO",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::RELATIONSHIP_TYPES
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' RELATIONSHIP_TYPES(type = "sct")
#' RELATIONSHIP_TYPES("finding site", type = "sct")
#' }
#'
#' @export
RELATIONSHIP_TYPES <- function(
  pattern = NULL,
  type = getOption("codeminer.code_type"),
  relationship_version = "latest",
  lookup_version = "latest",
  ignore_case = TRUE,
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  body_params <- list(
    pattern = pattern,
    type = type,
    relationship_version = relationship_version,
    lookup_version = lookup_version,
    ignore_case = ignore_case,
    preferred_description_only = preferred_description_only,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/RELATIONSHIP_TYPES",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::MAP
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' MAP("J45", from = "icd10", to = "sct")
#' }
#'
#' @export
MAP <- function(
  ...,
  from = getOption("codeminer.map_from"),
  to = getOption("codeminer.map_to"),
  map_version = "latest",
  lookup_version = "latest",
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  collected <- codeminer::collect_codes_input(..., type = from)
  from <- collected$code_type %||% from
  map_version <- resolve_version_arg(
    map_version,
    "mapping",
    mapping_key(from, to)
  )
  lookup_version <- resolve_version_arg(lookup_version, "lookup", to)

  body_params <- list(
    codes = collected$codes,
    from = from,
    to = to,
    map_version = map_version,
    lookup_version = lookup_version,
    col_filters = col_filters
  )

  api_request(
    endpoint = "/MAP",
    body_params = body_params,
    .return_raw = .return_raw,
    auth = auth
  )
}

#' @inherit codeminer::get_relationship_tree
#' @inheritParams DESCRIPTION
#'
#' @examples
#' \dontrun{
#' get_relationship_tree("E10", type = "icd10")
#' }
#'
#' @export
get_relationship_tree <- function(
  codes,
  type = getOption("codeminer.code_type"),
  expand_to_descendants = TRUE,
  max_codes = getOption("codeminer.max_tree_codes", default = 10000),
  relationship_version = "latest",
  lookup_version = "latest",
  col_filters = getOption("codeminer.col_filters", default = "default"),
  preferred_description_only = TRUE,
  .return_raw = FALSE,
  auth = auth_current()
) {
  lookup_version <- resolve_version_arg(lookup_version, "lookup", type)
  relationship_version <- resolve_version_arg(
    relationship_version,
    "relationship",
    type
  )

  body_params <- list(
    codes = codes,
    type = type,
    expand_to_descendants = expand_to_descendants,
    max_codes = max_codes,
    relationship_version = relationship_version,
    lookup_version = lookup_version,
    col_filters = col_filters,
    preferred_description_only = preferred_description_only
  )

  api_request(
    endpoint = "/get_relationship_tree",
    body_params = body_params,
    .return_raw = .return_raw,
    .parse_result = function(result) {
      list(
        nodes = tibble::as_tibble(result$nodes),
        edges = tibble::as_tibble(result$edges)
      )
    },
    auth = auth
  )
}

#' Get CodeMiner database metadata
#'
#' Returns metadata about the lookup, mapping, and relationship tables
#' available in the CodeMiner database connected to the API server.
#'
#' @param type Character vector of metadata types to return. Must be one or
#'   more of `"lookup"`, `"mapping"`, `"relationship"`. Defaults to all three.
#' @param .return_raw Logical. If `TRUE`, return raw httr2 response object.
#'   If `FALSE` (default), parse JSON and return as list of data frames.
#' @param auth Authentication strategy (see [auth_strategies]). Defaults to
#'   [auth_current()]; see `vignette("authenticated-requests")`.
#'
#' @return If a single type is requested, a data frame. If multiple types are
#'   requested, a named list of data frames. Each has one row per registered
#'   version of a table, with a logical column `is_latest` that is `TRUE` on
#'   the version used when none is chosen (it needs a server running a
#'   `codeminer` that reports it).
#'
#' @examples
#' \dontrun{
#' # All metadata
#' get_codeminer_metadata()
#'
#' # Just lookup tables
#' get_codeminer_metadata("lookup")
#'
#' # Lookup and mapping
#' get_codeminer_metadata(c("lookup", "mapping"))
#' }
#'
#' @seealso [check_api_connection()] for diagnostics
#' @export
get_codeminer_metadata <- function(
  type = c("lookup", "mapping", "relationship"),
  .return_raw = FALSE,
  auth = auth_current()
) {
  type <- match.arg(type, several.ok = TRUE)

  query_params <- list(type = paste(type, collapse = ","))

  # Use .return_raw = TRUE because metadata returns a list of data frames,
  # not a single codelist tibble
  response <- api_request(
    endpoint = "/metadata",
    query_params = query_params,
    .return_raw = TRUE,
    auth = auth
  )

  if (.return_raw) {
    return(response)
  }

  # Use simplifyVector = TRUE but handle carefully
  parsed <- httr2::resp_body_json(response, simplifyVector = TRUE)
  print_captured_warnings_and_messages(parsed)

  result <- parsed$result

  # Single type: result is already a data frame from simplifyVector
  if (length(type) == 1L) {
    if (is.data.frame(result)) {
      return(tibble::as_tibble(result))
    }
    # Column-oriented list -> data frame
    return(metadata_columns_to_tibble(result))
  }

  # Multiple types: named list of data frames
  purrr::map(result, \(tbl) {
    if (is.data.frame(tbl)) {
      tibble::as_tibble(tbl)
    } else {
      metadata_columns_to_tibble(tbl)
    }
  })
}

# Atomic columns keep their type, so a logical column such as `is_latest`
# isn't forced to text. Only a list column (one holding JSON nulls) is filled.
metadata_columns_to_tibble <- function(columns) {
  tibble::as_tibble(purrr::map(columns, \(col) {
    if (is.list(col)) {
      purrr::map_chr(col, \(x) x %||% NA_character_)
    } else {
      col
    }
  }))
}

#' Describe the database the API serves
#'
#' Returns the build of the database behind the API, from its `_db_metadata`
#' record. Settings files written with [write_codeminer_settings()] record it,
#' so [use_codeminer_settings()] can say when a file was written against
#' another build.
#'
#' @inheritParams get_codeminer_metadata
#' @return A named list with any of `built_at`, `schema_version`,
#'   `built_with_codeminer_version` and `built_with_sha`, each a string.
#'   Fields the database does not record are left out, so an empty list means
#'   the database records no build.
#'
#' @examples
#' \dontrun{
#' get_database_description()
#' }
#'
#' @seealso [get_codeminer_metadata()] for the tables the database holds.
#' @export
get_database_description <- function(
  .return_raw = FALSE,
  auth = auth_current()
) {
  api_request(
    endpoint = "/database",
    .return_raw = .return_raw,
    .parse_result = \(result) as.list(result %||% list()),
    auth = auth
  )
}

#' Internal client wrapper for condition testing endpoint
#'
#' Not exported. Used only in unit tests.
#'
#' @keywords internal
#' @noRd
test_conditions <- function(
  message_class = "codeminer_message",
  warning_class = "codeminer_warning",
  error_class = "codeminer_error",
  error = TRUE,
  structured_warning = FALSE
) {
  query_params <- list(
    message_class = message_class,
    warning_class = warning_class,
    error_class = error_class,
    error = error,
    structured_warning = structured_warning
  )

  api_request(
    endpoint = "/TEST_CONDITIONS",
    query_params = query_params,
    .return_raw = FALSE
  )
}
