# Introduction to codeminer.api

## Overview

`codeminer.api` provides two things:

1.  A **REST API server** that exposes all `codeminer` query functions
    as HTTP endpoints.
2.  **Client wrapper functions**
    ([`CODES()`](https://codeminer-io.github.io/codeminer.api/reference/CODES.md),
    [`DESCRIPTION()`](https://codeminer-io.github.io/codeminer.api/reference/DESCRIPTION.md),
    [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md),
    etc.) that are drop-in replacements for the equivalent `codeminer`
    functions – same signatures, same outputs, same messages and errors
    – except the work happens on the server.

## Setup

### 1. Set the database path

Point `CODEMINER_DB_PATH` at your CodeMiner database:

``` r

# Set for the current session
Sys.setenv(CODEMINER_DB_PATH = "/path/to/your/codeminer.duckdb")

# Or create a dummy database for testing
db_path <- tempfile(fileext = ".duckdb")
codeminer::create_dummy_database(db_path)
Sys.setenv(CODEMINER_DB_PATH = db_path)
```

### 2. Start the API server

``` r

library(codeminer.api)

# Start in background (returns immediately)
bg <- run_codeminer_api(
  host = "127.0.0.1",
  port = 8000,
  background = TRUE
)

# Check it's alive
bg$is_alive()
```

### 3. Point the client at the server

``` r

options(codeminer.api.url = "http://127.0.0.1:8000")
```

### 4. Set defaults with options (optional)

The client wrappers read the same options as `codeminer`, so you can set
your defaults once instead of naming them on every call:

``` r

options(codeminer.code_type = "ICD-10")

DESCRIPTION("asthma")
```

| Option | Default for |
|----|----|
| `codeminer.code_type` | `type` |
| `codeminer.lookup_version` | `lookup_version`: one string for every code type, or a named vector per code type (otherwise `"latest"`) |
| `codeminer.relationship_version` | `relationship_version`, likewise |
| `codeminer.map_version` | `map_version` in [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md), likewise, keyed `"from > to"` |
| `codeminer.map_from` | `from` in [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md) |
| `codeminer.map_to` | `to` in [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md) |
| `codeminer.col_filters` | `col_filters` (otherwise `"default"`) |
| `codeminer.max_traversal_nodes` | `max_nodes` on hierarchy and attribute queries (otherwise 20000) |
| `codeminer.max_tree_codes` | `max_codes` in [`get_relationship_tree()`](https://codeminer-io.github.io/codeminer.api/reference/get_relationship_tree.md) (otherwise 10000) |

An explicit argument always takes priority over an option. As in
`codeminer`:

- `codeminer.code_type` doesn’t apply to
  [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md),
  so set `codeminer.map_from` and `codeminer.map_to` as well if you want
  defaults there.
- A codelist of a different code type to `codeminer.code_type` is an
  error, even if you didn’t pass `type`. Change the option or pass the
  matching `type`.
- `codeminer.col_filters` takes the same shapes as the `col_filters`
  argument, so
  `options(codeminer.col_filters = list(relationship = list("SNOMED CT" = NA)))`
  includes inactive SNOMED CT relationships in every query of a script.
  `options(codeminer.col_filters = NA)` turns filtering off; `NULL`
  would unset the option, returning to the server’s defaults. A value
  the server rejects fails on every call, so fix it at the source.
- The version options take one string for every code type or a named
  vector per code type, e.g.
  `options(codeminer.lookup_version = c("SNOMED CT" = "uk_sct2mo_43.1.0"))`;
  code types not named resolve to `"latest"`, the registered version
  whose string holds the largest number.
  [`codeminer::option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html)
  shows what a key resolves to, and
  [`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer.api/reference/get_codeminer_metadata.md)
  lists what is registered.
- The limit options are client-side defaults for the `max_nodes` and
  `max_codes` arguments. The server applies no cap of its own.
- [`with_type()`](https://codeminer-io.github.io/codeminer/reference/with_type.html)
  and
  [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.html)
  are re-exported from `codeminer`. They set the corresponding options
  for the duration of an expression, so they work the same way over the
  API as they do locally.
- The server URL is the `codeminer.api.url` option, else the
  `CODEMINER_BASE_URL` environment variable, else
  `http://127.0.0.1:8000`.

The options are read in the client session, and a value the server
doesn’t recognise fails with the same error as passing it as an
argument.

## Using the client wrappers

The client wrappers mirror `codeminer` exactly. If you already know
`codeminer`, you know `codeminer.api`:

### Search descriptions

``` r

# Find ICD-10 codes mentioning "asthma"
DESCRIPTION("asthma", type = "ICD-10")
```

### Look up specific codes

``` r

# Single code
CODES("J45", type = "ICD-10")

# Multiple codes
CODES("J45", "E11", "I10", type = "ICD-10")

# Pipe-separated syntax works too
CODES("J45 || E11 || I10", type = "ICD-10")
```

### Search codes by pattern

``` r

# Regex match on code values
CODES_LIKE("^J45", type = "ICD-10")
```

### Hierarchy traversal

``` r

# All descendants (transitive children)
CHILDREN("J45", type = "ICD-10")

# Immediate children only
N_CHILDREN("J45", depth = 1, type = "ICD-10")

# All ancestors
PARENTS("J450", type = "ICD-10")

# Immediate parents only
N_PARENTS("J450", depth = 1, type = "ICD-10")
```

### Attributes

``` r

# Get attributes for codes
ATTRIBUTES_FOR("73211009", type = "sct")

# Get codes that have certain attributes
HAS_ATTRIBUTES("73211009", type = "sct")
```

### Relationship types

``` r

# What relationship types originate from these codes?
RELATIONSHIP_TYPES_FROM("73211009", type = "sct")

# What relationship types point to these codes?
RELATIONSHIP_TYPES_TO("73211009", type = "sct")
```

### Code mapping

``` r

# Map ICD-10 codes to Read 2
MAP("J45", from = "ICD-10", to = "Read 2")
```

### Database metadata

``` r

# Discover what code types and versions are available
get_codeminer_metadata()

# Just lookup tables
get_codeminer_metadata("lookup")

# Lookup and mapping tables
get_codeminer_metadata(c("lookup", "mapping"))
```

## Transparency: API vs local

The client wrappers are designed to be transparent. You should not be
able to tell the difference between calling through the API and calling
`codeminer` directly:

``` r

# These should produce identical results
codeminer.api::CODES("J45", type = "ICD-10")
codeminer::CODES("J45", type = "ICD-10")

# Errors and warnings are also reproduced faithfully
codeminer.api::CODES("nonexistent", type = "ICD-10")
codeminer::CODES("nonexistent", type = "ICD-10")
```

## Using the REST API directly

You can also call the endpoints directly with `httr2` or `curl`. All
data endpoints accept POST requests with a JSON body:

``` r

library(httr2)

response <- request("http://127.0.0.1:8000/DESCRIPTION") |>
  req_method("POST") |>
  req_body_json(list(pattern = "asthma", type = "ICD-10")) |>
  req_perform()

resp_body_json(response, simplifyVector = TRUE)
```

Or from the command line:

``` bash
curl -X POST http://127.0.0.1:8000/DESCRIPTION \
  -H "Content-Type: application/json" \
  -d '{"pattern": "asthma", "type": "ICD-10"}'
```

### Available endpoints

| Endpoint | Parameters |
|----|----|
| `GET /health` | (none) |
| `POST /DESCRIPTION` | `pattern`, `type`, `lookup_version`, `ignore_case`, `preferred_description_only`, `col_filters` |
| `POST /CODES` | `codes`, `type`, `lookup_version`, `preferred_description_only`, `col_filters` |
| `POST /CODES_LIKE` | `pattern`, `type`, `lookup_version`, `preferred_description_only`, `col_filters` |
| `POST /DESCRIPTION_CHUNK`, `POST /CODES_ALL_CHUNK`, `POST /CODES_LIKE_CHUNK` | paging variants used by other front ends; no client wrapper |
| `POST /CHILDREN` | `codes`, `type`, `lookup_version`, `relationship_version`, `preferred_description_only`, `max_nodes`, `col_filters` |
| `POST /N_CHILDREN` | `codes`, `depth`, `type`, `lookup_version`, `relationship_version`, `preferred_description_only`, `max_nodes`, `col_filters` |
| `POST /PARENTS` | `codes`, `type`, `lookup_version`, `relationship_version`, `preferred_description_only`, `max_nodes`, `col_filters` |
| `POST /N_PARENTS` | `codes`, `depth`, `type`, `lookup_version`, `relationship_version`, `preferred_description_only`, `max_nodes`, `col_filters` |
| `POST /ATTRIBUTES_FOR` | `codes`, `type`, `lookup_version`, `relationship_version`, `relationship_types`, `preferred_description_only`, `max_nodes`, `col_filters` |
| `POST /HAS_ATTRIBUTES` | `codes`, `type`, `lookup_version`, `relationship_version`, `relationship_types`, `preferred_description_only`, `max_nodes`, `col_filters` |
| `POST /RELATIONSHIP_TYPES_FROM` | `codes`, `type`, `relationship_version`, `lookup_version`, `preferred_description_only`, `col_filters` |
| `POST /RELATIONSHIP_TYPES_TO` | `codes`, `type`, `relationship_version`, `lookup_version`, `preferred_description_only`, `col_filters` |
| `POST /RELATIONSHIP_TYPES` | `pattern`, `ignore_case`, `type`, `relationship_version`, `lookup_version`, `preferred_description_only`, `col_filters` |
| `POST /MAP` | `codes`, `from`, `to`, `map_version`, `lookup_version`, `col_filters` |
| `POST /get_relationship_tree` | `codes`, `type`, `expand_to_descendants`, `max_codes`, `relationship_version`, `lookup_version`, `preferred_description_only`, `col_filters` |
| `GET /metadata` | `type` (optional, comma-separated: `lookup`, `mapping`, `relationship`) |

### Swagger UI

When the server is running with `docs = TRUE` (the default), interactive
API documentation is available at `http://127.0.0.1:8000/__docs__/`.

## Checking the connection

``` r

# Diagnostic function
check_api_connection()
```

## Stopping the server

``` r

bg$kill()
bg$is_alive()
```

## Docker deployment

For production use, the package includes a `Dockerfile` and
`docker-compose.yml`:

``` bash
# Build and run
docker-compose up -d

# Mount your real database
# Edit docker-compose.yml to map your data directory:
#   volumes:
#     - /path/to/your/data:/data
```

## Troubleshooting

**“CODEMINER_DB_PATH not set”** – Set the environment variable before
starting the server:

``` r

Sys.setenv(CODEMINER_DB_PATH = "/path/to/your/codeminer.duckdb")
```

**“Failed to connect to CodeMiner API”** – The server isn’t running or
the URL is wrong:

``` r

# Check the configured URL
getOption("codeminer.api.url")

# Test the connection
check_api_connection()
```

**Background process died** – Check the error output:

``` r

if (!bg$is_alive()) {
  cat(bg$read_all_error())
}
```
