# Build a flat nodes/edges tree view for a set of codes

Given a set of seed `codes`, returns a `list(nodes, edges)` suitable for
hierarchy analysis or tree rendering (e.g. `data.tree`, `ggraph`,
`visNetwork`). By default the seed is first expanded into its full
descendant set, then the parent/child edges *among* that set are
returned alongside a node table carrying term and category.

## Usage

``` r
get_relationship_tree(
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
)
```

## Arguments

- codes:

  Character vector of seed codes.

- type:

  The code type (character). Can also be configured via the
  `codeminer.code_type` option.

- expand_to_descendants:

  Logical. If `TRUE` (default), `codes` are expanded to include all
  descendants via
  [`graph_closure()`](https://codeminer-io.github.io/codeminer/reference/graph_closure.html)
  before collecting edges and nodes. If `FALSE`, `codes` is used as-is.

- max_codes:

  Integer. Maximum size of the (expanded) code set. Aborts with class
  `codeminer_max_tree_codes_exceeded` if exceeded. Defaults to
  `getOption("codeminer.max_tree_codes", default = 10000)` — a guardrail
  against accidentally materialising a SNOMED-sized subgraph in R
  memory.

- relationship_version:

  Relationship table version. Default `"latest"`: the
  `codeminer.relationship_version` option's entry for `type` where set,
  else the latest registered version. See
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html).

- lookup_version:

  Lookup table version. Default `"latest"`: the
  `codeminer.lookup_version` option's entry for `type` where set, else
  the latest registered version.

- col_filters:

  Column filters for the tables this query touches (the relationship
  table and the lookup table, each addressed by its own type + key). See
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html)
  for details.

- preferred_description_only:

  Logical. If `TRUE` (default), node `term` is the preferred description
  only (one row per code).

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

A plain `list` with two tibbles:

- `nodes`:

  `code`, `term`, `category`, `in_input_set` (logical: `TRUE` for codes
  in the original input, `FALSE` for codes added by descendant
  expansion).

- `edges`:

  `parent`, `child` — one row per hierarchical edge among the (expanded)
  code set.

Orphan codes (in the set but with no hierarchical edges) appear in
`nodes` with no rows in `edges`.

## Details

Internally composes
[`graph_closure()`](https://codeminer-io.github.io/codeminer/reference/graph_closure.html)
(for descendant expansion) and the filtered
[`get_relationship_table()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_table.html)
/
[`get_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/get_lookup_table.html)
getters. Edges are restricted to the hierarchical relationship type
defined by `child_parent_relationship_code` in the relationship metadata
— non hierarchical edges (e.g. SNOMED "has finding site") are excluded.

## Options

- `codeminer.max_tree_codes`: default size cap for the expanded code
  set. Overridden by the `max_codes` argument.

- `codeminer.code_type`: default for `type`, shared with
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html)
  /
  [`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html)
  /
  [`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html).

- `codeminer.lookup_version`, `codeminer.relationship_version`: the
  versions used when the arguments are `"latest"`; see
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html).

## See also

[`get_relationship_table()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_table.html)
for raw edges,
[`get_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/get_lookup_table.html)
for terms,
[`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html)
/
[`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html)
for flat codelist traversal.

Other Clinical code lookups and mappings:
[`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html),
[`CODES_ALL_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_ALL_CHUNK.html),
[`CODES_LIKE_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_LIKE_CHUNK.html),
[`DESCRIPTION_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION_CHUNK.html),
[`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.html),
[`get_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/get_lookup_table.html),
[`get_mapping_table()`](https://codeminer-io.github.io/codeminer/reference/get_mapping_table.html),
[`get_relationship_table()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_table.html)

## Examples

``` r
if (FALSE) { # \dontrun{
get_relationship_tree("E10", type = "icd10")
} # }
```
