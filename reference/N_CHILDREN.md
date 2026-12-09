# Retrieve parent or child codes

Returns immediate or transitive parent or child codes for the given
codes by traversing the relationship graph.

## Usage

``` r
N_CHILDREN(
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
)
```

## Arguments

- ...:

  Codes to start from. Supports flexible input like
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html).

- depth:

  Integer. Maximum number of steps to traverse. Use `Inf` for transitive
  closure (all ancestors/descendants). Only used by
  [`N_PARENTS()`](https://codeminer-io.github.io/codeminer.api/reference/N_PARENTS.md)
  and `N_CHILDREN()`.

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

A data frame of codes and descriptions.

## Details

Use
[`N_PARENTS()`](https://codeminer-io.github.io/codeminer.api/reference/N_PARENTS.md)/`N_CHILDREN()`
for immediate relationships (one step), and
[`PARENTS()`](https://codeminer-io.github.io/codeminer.api/reference/PARENTS.md)/[`CHILDREN()`](https://codeminer-io.github.io/codeminer.api/reference/CHILDREN.md)
for transitive closure (all reachable ancestors/descendants).

## See also

Other Code relationships:
[`attributes`](https://codeminer-io.github.io/codeminer/reference/attributes.html),
[`relationship_types`](https://codeminer-io.github.io/codeminer/reference/relationship_types.html)

## Examples

``` r
if (FALSE) { # \dontrun{
N_CHILDREN("73211009", depth = 2, type = "sct")
} # }
```
