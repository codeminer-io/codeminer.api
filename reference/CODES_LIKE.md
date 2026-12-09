# Look up descriptions for clinical codes

Returns a codelist with descriptions for the codes of interest. Supports
flexible input: character vectors, `||` separated strings, or data
frames.

## Usage

``` r
CODES_LIKE(
  pattern,
  type = getOption("codeminer.code_type"),
  lookup_version = "latest",
  preferred_description_only = TRUE,
  col_filters = getOption("codeminer.col_filters", default = "default"),
  .return_raw = FALSE,
  auth = auth_current()
)
```

## Arguments

- pattern:

  a regular expression to search for

- type:

  character. Type of clinical code system to be searched. Optional if
  input is a data frame with code_type column. Depends on what is
  available in the lookup tables. See
  [`add_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/add_lookup_table.html)
  on how to add new lookup tables. This can also be configured through
  the `codeminer.code_type` option.

- lookup_version:

  character. Version of the lookup table to use. Default `"latest"`: the
  `codeminer.lookup_version` option's entry for this code type where
  set, else the latest registered version. The option takes one version
  string for every code type or a named vector per code type; see
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.html)
  and `vignette("configure-queries")`. An explicit version always wins.

- preferred_description_only:

  logical. If `TRUE`, only returns the preferred description for each
  code. Default: `TRUE`.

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

A `codeminer_codelist` object (tibble) containing the codes and their
descriptions

## Details

`CODES_LIKE` searches for codes that match a given regular expression.
The matching is case-insensitive.

## See also

[`add_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/add_lookup_table.html)
for adding new lookup tables to the database.

Other Clinical code lookups and mappings:
[`CODES_ALL_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_ALL_CHUNK.html),
[`CODES_LIKE_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_LIKE_CHUNK.html),
[`DESCRIPTION_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION_CHUNK.html),
[`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.html),
[`get_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/get_lookup_table.html),
[`get_mapping_table()`](https://codeminer-io.github.io/codeminer/reference/get_mapping_table.html),
[`get_relationship_table()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_table.html),
[`get_relationship_tree()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_tree.html)

## Examples

``` r
if (FALSE) { # \dontrun{
CODES_LIKE(pattern = "^J45", type = "icd10")
} # }
```
