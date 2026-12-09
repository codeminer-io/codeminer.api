# Search for codes that match a description

Returns a codelist with clinical codes that match the provided
description pattern.

## Usage

``` r
DESCRIPTION(
  pattern,
  type = getOption("codeminer.code_type"),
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

  The description to search for. See
  [`stringr::str_detect()`](https://stringr.tidyverse.org/reference/str_detect.html)
  for details.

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

- ignore_case:

  If `TRUE` (default), ignore case in `description`.

- preferred_description_only:

  `logical`. If `TRUE` (default), return only preferred descriptions.

- col_filters:

  Column filter specification. Use `"default"` for the server's default
  filters, `NULL` for no filtering, or a table-keyed list — top-level
  names `lookup` / `relationship` / `mapping`, keyed by code type (or
  `"from > to"` pair for mappings), e.g.
  `list(lookup = list("SNOMED CT" = list(active_concept = "1")))`. Each
  table entry replaces that table's default filters wholesale and
  reaches every table the query touches (e.g. both the mapping table and
  the target lookup for
  [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md)).
  See
  [`codeminer::CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html)
  for full details of the accepted forms.

  Defaults from the `codeminer.col_filters` option, which takes the same
  shapes, so one [`options()`](https://rdrr.io/r/base/options.html) call
  in a script's setup applies a filter to every query; an explicit
  argument always wins. To turn filtering off through the option use
  `options(codeminer.col_filters = NA)` (`NULL` would unset the option).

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

A `codeminer_codelist` with codes that match the description.

## See also

[`CODES()`](https://codeminer-io.github.io/codeminer.api/reference/CODES.md)
for looking up specific codes,
[`check_api_connection()`](https://codeminer-io.github.io/codeminer.api/reference/check_api_connection.md)
for diagnostics

## Examples

``` r
if (FALSE) { # \dontrun{
DESCRIPTION(pattern = "asthma", type = "icd10")
} # }
```
