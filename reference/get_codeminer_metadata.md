# Get CodeMiner database metadata

Returns metadata about the lookup, mapping, and relationship tables
available in the CodeMiner database connected to the API server.

## Usage

``` r
get_codeminer_metadata(
  type = c("lookup", "mapping", "relationship"),
  .return_raw = FALSE,
  auth = auth_current()
)
```

## Arguments

- type:

  Character vector of metadata types to return. Must be one or more of
  `"lookup"`, `"mapping"`, `"relationship"`. Defaults to all three.

- .return_raw:

  Logical. If `TRUE`, return raw httr2 response object. If `FALSE`
  (default), parse JSON and return as list of data frames.

- auth:

  Authentication strategy (see
  [auth_strategies](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)).
  Defaults to
  [`auth_current()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md);
  see
  [`vignette("authenticated-requests")`](https://codeminer-io.github.io/codeminer.api/articles/authenticated-requests.md).

## Value

If a single type is requested, a data frame. If multiple types are
requested, a named list of data frames. Each has one row per registered
version of a table, with a logical column `is_latest` that is `TRUE` on
the version used when none is chosen (it needs a server running a
`codeminer` that reports it).

## See also

[`check_api_connection()`](https://codeminer-io.github.io/codeminer.api/reference/check_api_connection.md)
for diagnostics

## Examples

``` r
if (FALSE) { # \dontrun{
# All metadata
get_codeminer_metadata()

# Just lookup tables
get_codeminer_metadata("lookup")

# Lookup and mapping
get_codeminer_metadata(c("lookup", "mapping"))
} # }
```
