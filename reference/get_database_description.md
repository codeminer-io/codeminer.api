# Describe the database the API serves

Returns the build of the database behind the API, from its
`_db_metadata` record. Settings files written with
[`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
record it, so
[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
can say when a file was written against another build.

## Usage

``` r
get_database_description(.return_raw = FALSE, auth = auth_current())
```

## Arguments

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

A named list with any of `built_at`, `schema_version`,
`built_with_codeminer_version` and `built_with_sha`, each a string.
Fields the database does not record are left out, so an empty list means
the database records no build.

## See also

[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer.api/reference/get_codeminer_metadata.md)
for the tables the database holds.

## Examples

``` r
if (FALSE) { # \dontrun{
get_database_description()
} # }
```
