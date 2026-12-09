# Relationship types

Return relationship types as a `codeminer_codelist`, with each type's
description looked up from the lookup table where available.

## Usage

``` r
RELATIONSHIP_TYPES(
  pattern = NULL,
  type = getOption("codeminer.code_type"),
  relationship_version = "latest",
  lookup_version = "latest",
  ignore_case = TRUE,
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
)
```

## Arguments

- pattern:

  Optional description pattern to filter the relationship types by. See
  [`stringr::str_detect()`](https://stringr.tidyverse.org/reference/str_detect.html)
  for details. `NULL` (default) returns all types.

- type:

  Code type (character).

- relationship_version:

  Relationship table version. Default `"latest"`: the
  `codeminer.relationship_version` option's entry for `type` where set,
  else the latest registered version.

- lookup_version:

  Lookup table version. Default `"latest"`: the
  `codeminer.lookup_version` option's entry for `type` where set, else
  the latest registered version. See
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html).

- ignore_case:

  If `TRUE` (default), ignore case when matching `pattern`.

- preferred_description_only:

  Logical. If `TRUE`, return only preferred descriptions.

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

A `codeminer_codelist` of relationship types with their descriptions.

## Details

- [`RELATIONSHIP_TYPES_FROM()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES_FROM.md) -
  types originating from the supplied codes.

- [`RELATIONSHIP_TYPES_TO()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES_TO.md) -
  types pointing to the supplied codes.

- `RELATIONSHIP_TYPES()` - all types in a code type's relationship
  table, optionally filtered by a description `pattern` (like
  [`DESCRIPTION()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION.html)).

Relationship types are themselves codes (e.g. a SNOMED CT relationship
type is a concept id), so they are described via the lookup table. A
type with no matching lookup entry falls back to using its own value as
the description.

These functions are not applicable to purely hierarchical relationship
tables (those with no type column); they error in that case. Use
[`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html)
/
[`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html)
to traverse a hierarchy.

## See also

Other Code relationships:
[`attributes`](https://codeminer-io.github.io/codeminer/reference/attributes.html),
[`parent_child_retrieval`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html)

## Examples

``` r
if (FALSE) { # \dontrun{
RELATIONSHIP_TYPES(type = "sct")
RELATIONSHIP_TYPES("finding site", type = "sct")
} # }
```
