# Record the body each client function sends, without a server
local_capture_requests <- function(.env = parent.frame()) {
  calls <- new.env()
  calls$body <- NULL
  calls$query <- NULL

  testthat::local_mocked_bindings(
    api_request = function(query_params = list(), body_params = NULL, ...) {
      calls$body <- body_params
      calls$query <- query_params
      list(result = list())
    },
    .package = "codeminer.api",
    .env = .env
  )
  # These tests only look at request bodies, with made-up versions; the
  # local database the test session has connected would otherwise warn that
  # those versions are not registered.
  testthat::local_mocked_bindings(
    check_version_option_registered = function(...) TRUE,
    .package = "codeminer",
    .env = .env
  )

  calls
}

local_unset_codeminer_options <- function(.env = parent.frame()) {
  withr::local_options(
    codeminer.code_type = NULL,
    codeminer.lookup_version = NULL,
    codeminer.relationship_version = NULL,
    codeminer.map_version = NULL,
    codeminer.map_from = NULL,
    codeminer.map_to = NULL,
    codeminer.col_filters = NULL,
    codeminer.max_traversal_nodes = NULL,
    codeminer.max_tree_codes = NULL,
    .local_envir = .env
  )
}

# One call per client function taking `type`, each with no `type` argument
type_calls <- list(
  DESCRIPTION = function(...) DESCRIPTION("asthma", ...),
  CODES = function(...) CODES("J45", ...),
  CODES_LIKE = function(...) CODES_LIKE("^J45", ...),
  CHILDREN = function(...) CHILDREN("J45", ...),
  N_CHILDREN = function(...) N_CHILDREN("J45", ...),
  PARENTS = function(...) PARENTS("J45", ...),
  N_PARENTS = function(...) N_PARENTS("J45", ...),
  ATTRIBUTES_FOR = function(...) ATTRIBUTES_FOR("J45", ...),
  HAS_ATTRIBUTES = function(...) HAS_ATTRIBUTES("J45", ...),
  RELATIONSHIP_TYPES = function(...) RELATIONSHIP_TYPES(...),
  RELATIONSHIP_TYPES_FROM = function(...) RELATIONSHIP_TYPES_FROM("J45", ...),
  RELATIONSHIP_TYPES_TO = function(...) RELATIONSHIP_TYPES_TO("J45", ...),
  get_relationship_tree = function(...) get_relationship_tree("J45", ...)
)

test_that("type defaults from codeminer.code_type", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(codeminer.code_type = "ICD-10")

  for (fn in names(type_calls)) {
    calls$body <- NULL
    type_calls[[fn]]()
    expect_identical(calls$body$type, "ICD-10", label = fn)
  }
})

test_that("explicit type overrides codeminer.code_type", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(codeminer.code_type = "ICD-10")

  for (fn in names(type_calls)) {
    calls$body <- NULL
    type_calls[[fn]](type = "Read v3")
    expect_identical(calls$body$type, "Read v3", label = fn)
  }
})

test_that("unset options send a NULL type and latest versions", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()

  for (fn in names(type_calls)) {
    calls$body <- NULL
    type_calls[[fn]]()
    expect_null(calls$body$type, label = fn)
    for (version in c("lookup_version", "relationship_version")) {
      if (version %in% names(calls$body)) {
        expect_identical(calls$body[[version]], "latest", label = fn)
      }
    }
  }
})

test_that("version arguments default from their options", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(
    codeminer.lookup_version = c("ICD-10" = "lkp-1"),
    codeminer.relationship_version = c("ICD-10" = "rel-1")
  )

  for (fn in names(type_calls)) {
    calls$body <- NULL
    type_calls[[fn]](type = "ICD-10")
    expect_identical(calls$body$lookup_version, "lkp-1", label = fn)
    if ("relationship_version" %in% names(formals(get(fn)))) {
      expect_identical(calls$body$relationship_version, "rel-1", label = fn)
    }
  }
})

test_that("named version options resolve per code type", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(
    codeminer.lookup_version = c("ICD-10" = "lkp-icd"),
    codeminer.relationship_version = list("ICD-10" = "rel-icd")
  )

  for (fn in names(type_calls)) {
    calls$body <- NULL
    type_calls[[fn]](type = "ICD-10")
    expect_identical(calls$body$lookup_version, "lkp-icd", label = fn)
    if ("relationship_version" %in% names(formals(get(fn)))) {
      expect_identical(calls$body$relationship_version, "rel-icd", label = fn)
    }

    # A code type the option does not name stays on latest
    calls$body <- NULL
    type_calls[[fn]](type = "Read v3")
    expect_identical(calls$body$lookup_version, "latest", label = fn)
  }

  # The key is the code type after a codelist has supplied it
  codelist <- data.frame(code = "J45", code_type = "ICD-10")
  CODES(codelist)
  expect_identical(calls$body$lookup_version, "lkp-icd")
})

test_that("MAP() keys the version options on its pair and target", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(
    codeminer.map_version = c("Read v3 > ICD-10" = "map-1"),
    codeminer.lookup_version = c("Read v3" = "lkp-r3", "ICD-10" = "lkp-icd")
  )

  MAP("J45", from = "ICD-10", to = "Read v3")
  expect_identical(calls$body$map_version, "map-1") # either direction
  expect_identical(calls$body$lookup_version, "lkp-r3") # the target lookup

  MAP("X", from = "Read v2", to = "ICD-10")
  expect_identical(calls$body$map_version, "latest")
  expect_identical(calls$body$lookup_version, "lkp-icd")

  # Unset from/to: no key, so latest
  withr::local_options(codeminer.map_from = NULL, codeminer.map_to = NULL)
  MAP("J45")
  expect_identical(calls$body$map_version, "latest")
})

test_that("a malformed version option errors at the call", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(codeminer.lookup_version = c("lkp-1", "lkp-2"))

  expect_error(
    CODES("J45", type = "ICD-10"),
    class = "codeminer_version_option_invalid"
  )
})

test_that("explicit version arguments override their options", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(
    codeminer.lookup_version = "lkp-1",
    codeminer.relationship_version = "rel-1"
  )

  CHILDREN(
    "J45",
    type = "ICD-10",
    lookup_version = "lkp-2",
    relationship_version = "rel-2"
  )

  expect_identical(calls$body$lookup_version, "lkp-2")
  expect_identical(calls$body$relationship_version, "rel-2")
})

test_that("MAP from, to and versions default from options", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(
    codeminer.map_from = "ICD-10",
    codeminer.map_to = "Read v3",
    codeminer.map_version = c("ICD-10 > Read v3" = "map-1"),
    codeminer.lookup_version = c("Read v3" = "lkp-1")
  )

  MAP("J45")

  expect_identical(calls$body$from, "ICD-10")
  expect_identical(calls$body$to, "Read v3")
  expect_identical(calls$body$map_version, "map-1")
  expect_identical(calls$body$lookup_version, "lkp-1")
})

test_that("explicit MAP arguments override options", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(
    codeminer.map_from = "ICD-10",
    codeminer.map_to = "Read v3",
    codeminer.map_version = "map-1"
  )

  MAP("X40J4", from = "Read v2", to = "BNF", map_version = "map-2")

  expect_identical(calls$body$from, "Read v2")
  expect_identical(calls$body$to, "BNF")
  expect_identical(calls$body$map_version, "map-2")
})

test_that("MAP with unset options sends NULL from/to and latest versions", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()

  MAP("J45")

  expect_null(calls$body$from)
  expect_null(calls$body$to)
  expect_identical(calls$body$map_version, "latest")
  expect_identical(calls$body$lookup_version, "latest")
})

test_that("codeminer.code_type does not supply MAP from or to", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(codeminer.code_type = "ICD-10")

  MAP("J45")

  expect_null(calls$body$from)
  expect_null(calls$body$to)
})

test_that("a codelist supplies MAP from when the option is unset", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  codelist <- data.frame(code = "J45", code_type = "ICD-10")

  MAP(codelist, to = "Read v3")

  expect_identical(calls$body$from, "ICD-10")
})

test_that("a codelist of another type conflicts with codeminer.code_type", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  codelist <- data.frame(code = "J45", code_type = "ICD-10")

  CODES(codelist)
  expect_identical(calls$body$type, "ICD-10")

  withr::local_options(codeminer.code_type = "Read v3")
  expect_error(CODES(codelist), class = "codeminer_error")
})

test_that("codeminer::with_type() reaches the client functions", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()

  codeminer::with_type("ICD-10", DESCRIPTION("asthma"))
  expect_identical(calls$body$type, "ICD-10")

  codeminer::with_type("Read v3", MAP("J45", from = "ICD-10"))
  expect_identical(calls$body$to, "Read v3")
})

test_that("with_col_filters() reaches the client functions", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  # A key the test database registers, so validation stays quiet
  scoped <- list(relationship = list("ICD-10" = NA))

  # Re-exported, so it works with only this package attached
  with_col_filters(scoped, CODES("J45", type = "ICD-10"))
  expect_identical(calls$body$col_filters, scoped)

  # Merged into an existing option by table key, then restored
  withr::local_options(
    codeminer.col_filters = list(lookup = list("ICD-10" = list(USAGE = "A")))
  )
  with_col_filters(scoped, CODES("J45", type = "ICD-10"))
  expect_identical(
    calls$body$col_filters,
    list(
      lookup = list("ICD-10" = list(USAGE = "A")),
      relationship = list("ICD-10" = NA)
    )
  )
  CODES("J45", type = "ICD-10")
  expect_identical(
    calls$body$col_filters,
    list(lookup = list("ICD-10" = list(USAGE = "A")))
  )

  # NA turns filtering off for the scope
  with_col_filters(NA, CODES("J45", type = "ICD-10"))
  expect_true(is.na(calls$body$col_filters))
})

test_that("get_codeminer_metadata ignores codeminer.code_type", {
  withr::local_options(
    codeminer.api.url = "http://localhost:8000",
    codeminer.code_type = "ICD-10"
  )
  query <- NULL

  local_mocked_bindings(
    api_request = function(endpoint, query_params = list(), ...) {
      query <<- query_params
      httr2::response(
        status_code = 200,
        headers = "Content-Type: application/json",
        body = charToRaw('{"result": {"code_type": ["ICD-10"]}}')
      )
    },
    .package = "codeminer.api"
  )

  get_codeminer_metadata("lookup")

  expect_identical(query$type, "lookup")
})

# One call per client function taking `col_filters`, each with no `col_filters`
col_filters_calls <- c(
  type_calls,
  # MAP() takes no `type`; swallow it so one loop covers every function
  list(MAP = function(type = NULL, ...) {
    MAP("J45", from = "ICD-10", to = "Read v3", ...)
  })
)

all_edges <- list(relationship = list("SNOMED CT" = NA))

test_that("unset options send today's request bodies", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()

  bodies <- list()
  for (fn in names(col_filters_calls)) {
    calls$body <- NULL
    col_filters_calls[[fn]](type = "ICD-10")
    expect_identical(calls$body$col_filters, "default", label = fn)
    bodies[[fn]] <- calls$body
  }

  # Recorded before col_filters read the option, so this proves an unset
  # option sends exactly the bodies it did then.
  expect_snapshot_value(bodies, style = "deparse")
})

test_that("col_filters defaults from codeminer.col_filters", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(codeminer.col_filters = all_edges)

  for (fn in names(col_filters_calls)) {
    calls$body <- NULL
    col_filters_calls[[fn]](type = "ICD-10")
    expect_identical(calls$body$col_filters, all_edges, label = fn)
  }
})

test_that("explicit col_filters overrides codeminer.col_filters", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(codeminer.col_filters = all_edges)
  other <- list(lookup = list("ICD-10" = list(USAGE = "A")))

  for (fn in names(col_filters_calls)) {
    calls$body <- NULL
    col_filters_calls[[fn]](type = "ICD-10", col_filters = other)
    expect_identical(calls$body$col_filters, other, label = fn)

    calls$body <- NULL
    col_filters_calls[[fn]](type = "ICD-10", col_filters = "default")
    expect_identical(calls$body$col_filters, "default", label = fn)

    calls$body <- NULL
    col_filters_calls[[fn]](type = "ICD-10", col_filters = NULL)
    expect_true("col_filters" %in% names(calls$body), label = fn)
    expect_null(calls$body$col_filters, label = fn)
  }
})

test_that("codeminer.col_filters = NA sends null, like col_filters = NULL", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()
  withr::local_options(codeminer.col_filters = NA)

  for (fn in names(col_filters_calls)) {
    calls$body <- NULL
    col_filters_calls[[fn]](type = "ICD-10")
    expect_true(is.na(calls$body$col_filters), label = fn)
  }

  # Both reach the server as JSON null
  to_json <- function(x) {
    jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", null = "null")
  }
  expect_identical(
    to_json(list(col_filters = NA)),
    to_json(list(col_filters = NULL))
  )
  expect_identical(
    as.character(to_json(all_edges)),
    '{"relationship":{"SNOMED CT":null}}'
  )
})

# Limits -----------------------------------------------------------------------

hierarchy_calls <- type_calls[c(
  "CHILDREN",
  "N_CHILDREN",
  "PARENTS",
  "N_PARENTS",
  "ATTRIBUTES_FOR",
  "HAS_ATTRIBUTES"
)]

test_that("max_nodes defaults from codeminer.max_traversal_nodes", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()

  for (fn in names(hierarchy_calls)) {
    calls$body <- NULL
    hierarchy_calls[[fn]](type = "ICD-10")
    expect_identical(calls$body$max_nodes, 20000L, label = fn)
  }

  withr::local_options(codeminer.max_traversal_nodes = 500L)
  for (fn in names(hierarchy_calls)) {
    calls$body <- NULL
    hierarchy_calls[[fn]](type = "ICD-10")
    expect_identical(calls$body$max_nodes, 500L, label = fn)
    hierarchy_calls[[fn]](type = "ICD-10", max_nodes = 7L)
    expect_identical(calls$body$max_nodes, 7L, label = fn)
  }

  # Functions without a traversal send no max_nodes
  CODES("J45", type = "ICD-10")
  expect_false("max_nodes" %in% names(calls$body))
})

test_that("max_codes defaults from codeminer.max_tree_codes", {
  calls <- local_capture_requests()
  local_unset_codeminer_options()

  get_relationship_tree("J45", type = "ICD-10")
  expect_identical(calls$body$max_codes, 10000)

  withr::local_options(codeminer.max_tree_codes = 50)
  get_relationship_tree("J45", type = "ICD-10")
  expect_identical(calls$body$max_codes, 50)
  get_relationship_tree("J45", type = "ICD-10", max_codes = 3)
  expect_identical(calls$body$max_codes, 3)
})

# API URL ----------------------------------------------------------------------

test_that("API URL: the option, else the environment variable, else local", {
  withr::local_options(codeminer.api.url = NULL)
  withr::local_envvar(CODEMINER_BASE_URL = NA)
  expect_identical(api_url(), "http://127.0.0.1:8000")

  withr::local_envvar(CODEMINER_BASE_URL = "http://env.example:9000/")
  expect_identical(api_url(), "http://env.example:9000")

  withr::local_options(codeminer.api.url = "http://opt.example:9001")
  expect_identical(api_url(), "http://opt.example:9001")

  withr::local_options(codeminer.api.url = "not a url")
  expect_error(api_url(), "http")
})
