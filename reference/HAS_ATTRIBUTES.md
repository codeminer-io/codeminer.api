# Get attributes or codes with attributes

These functions traverse the relationship graph to find attributes for
codes or codes that have specific attributes.

## Usage

``` r
HAS_ATTRIBUTES(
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
)
```

## Arguments

- ...:

  Codes to start from. Supports flexible input like
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html).

- type:

  Code type (character).

- lookup_version:

  Lookup table version. Default `"latest"`: the
  `codeminer.lookup_version` option's entry for `type` where set, else
  the latest registered version. See
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html).

- relationship_version:

  Relationship table version. Default `"latest"`: the
  `codeminer.relationship_version` option's entry for `type` where set,
  else the latest registered version.

- relationship_types:

  Relationship types to filter by. Can be a character vector, a
  `codeminer_codelist` (e.g. from
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html)),
  or a data frame with a `code` column. Supports `<<description>>`
  comments. If `NULL` (default), all relationship types are included.

- preferred_description_only:

  Logical. If `TRUE`, return only preferred descriptions.

- max_nodes:

  Integer. Ceiling on the number of codes the traversal can accumulate
  before aborting (checked after each generation of the traversal,
  before the next one runs). Defaults to
  `getOption("codeminer.max_traversal_nodes", default = 20000)`.

- col_filters:

  Column filters to apply. See
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html)
  for details.

- .return_raw:

  Logical. If `TRUE`, return raw httr2 response object. If `FALSE`
  (default), parse JSON and return as tibble.

- auth:

  Authentication strategy (see
  [auth_strategies](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)).
  Defaults to
  [`auth_current()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md),
  which resolves to the session-wide setting from
  [`auth_use()`](https://codeminer-io.github.io/codeminer.api/reference/auth_use.md),
  falling back to env-var-driven defaults via
  [`default_auth()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md).
  See
  [`vignette("authenticated-requests")`](https://codeminer-io.github.io/codeminer.api/articles/authenticated-requests.md).

## Value

A data frame of codes and descriptions

## Details

- [`ATTRIBUTES_FOR()`](https://codeminer-io.github.io/codeminer.api/reference/ATTRIBUTES_FOR.md)
  returns attribute codes for the supplied codes

- `HAS_ATTRIBUTES()` returns codes that have the specified attribute
  codes

## See also

Other Code relationships:
[`parent_child_retrieval`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html),
[`relationship_types`](https://codeminer-io.github.io/codeminer/reference/relationship_types.html)

## Examples

``` r
if (FALSE) { # \dontrun{
HAS_ATTRIBUTES("73211009", type = "sct")
} # }
```
