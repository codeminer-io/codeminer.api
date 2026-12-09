# Map clinical codes from one coding system to another

Map clinical codes from one coding system to another

## Usage

``` r
MAP(
  ...,
  from = getOption("codeminer.map_from"),
  to = getOption("codeminer.map_to"),
  map_version = "latest",
  lookup_version = "latest",
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
)
```

## Arguments

- ...:

  Codes to map. Supports flexible input like
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html).
  Special value: `"all"` returns all mapped codes.

- from:

  Coding system that `...` codes belong to. Optional if input is a
  codelist with code_type. Defaults from the `codeminer.map_from`
  option.

- to:

  Coding system to map codes to. Defaults from the `codeminer.map_to`
  option.

- map_version:

  Version of the mapping table to use. Default `"latest"`: the
  `codeminer.map_version` option's entry for `"from > to"` (either
  direction) where set, else the latest registered version. See
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html).
  `lookup_version` applies to the target (`to`) lookup.

- lookup_version:

  character. Version of the lookup table to use. Default `"latest"`: the
  `codeminer.lookup_version` option's entry for this code type where
  set, else the latest registered version. The option takes one version
  string for every code type or a named vector per code type; see
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html)
  and `vignette("configure-queries")`. An explicit version always wins.

- col_filters:

  Column filters for the tables this query touches. One of:

  - `"default"` (default): apply the `codeminer.col_filters` option
    where set, else the metadata-defined default filters. The option
    takes the same shapes as this argument: set it once in a script's
    setup (e.g.
    `options(codeminer.col_filters = list(relationship = list("SNOMED CT" = NA)))`)
    and every query applies it; `options(codeminer.col_filters = NA)`
    turns filtering off (`NULL` would unset the option).
    [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.html)
    sets it for one expression. See `vignette("configure-queries")`.

  - `NULL` (or `NA`): no filtering for any table this query touches.

  - A table-keyed list — the shape returned by
    [`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.html)
    — with top-level names `lookup` / `relationship` / `mapping`, keyed
    by code type (or `"from > to"` pair for mappings), e.g.
    `list(lookup = list("SNOMED CT" = list(active_concept = "1")))`.
    Each table entry *replaces* that table's current filters wholesale;
    tables the list does not name keep their option/default filters.
    `NA` as a table entry un-filters that one table. The filters reach
    every table the query touches (e.g. both the mapping table and the
    target lookup in
    [`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.html)).

  To tweak one column while keeping a table's other default filters,
  amend
  [`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.html)
  output and pass it back. Entries that match no registered table or
  column trigger a warning.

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

A `codeminer_codelist` of the mapped codes with their descriptions.

If using `codes = "all"`, returns the mapping table as a `data.frame`
with columns:

- `from`: the codes from the source code system

- `to`: the mapped codes from the destination system

## Details

If no mapping table matching the `from -> to` direction is found, but
there is a table for `to -> from`, `MAP()` will return the reverse
mapping with a warning. Note that this is not guaranteed to be correct,
as most mapping tables only work one way.

`MAP()` touches two tables: the mapping table (keyed `"from > to"` under
`mapping`) and the target lookup (keyed by `to` under `lookup`). The
`col_filters` argument reaches both, so the target lookup can be
restricted alongside the mapping table in one call; `col_filters = NULL`
un-filters both.

## See also

[`add_mapping_table()`](https://codeminer-io.github.io/codeminer/reference/add_mapping_table.html)
for adding new mapping tables to the codeminer database.

Other Clinical code lookups and mappings:
[`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html),
[`CODES_ALL_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_ALL_CHUNK.html),
[`CODES_LIKE_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_LIKE_CHUNK.html),
[`DESCRIPTION_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION_CHUNK.html),
[`get_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/get_lookup_table.html),
[`get_mapping_table()`](https://codeminer-io.github.io/codeminer/reference/get_mapping_table.html),
[`get_relationship_table()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_table.html),
[`get_relationship_tree()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_tree.html)

## Examples

``` r
if (FALSE) { # \dontrun{
MAP("J45", from = "icd10", to = "sct")
} # }
```
