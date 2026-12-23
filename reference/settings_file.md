# Save and load query settings for API queries

Settings files hold the `codeminer.lookup_version`,
`codeminer.relationship_version`, `codeminer.map_version` and
`codeminer.col_filters` options, which the client functions read. These
wrap the functions of the same names in codeminer so they work against
the API: the tables are read from its `/metadata` endpoint and the
database build from its `/database` endpoint, in place of a local
database.

## Usage

``` r
write_codeminer_settings(
  path,
  overwrite = FALSE,
  description = NULL,
  auth = auth_current()
)

use_codeminer_settings(
  x,
  apply = c("changes", "full"),
  strict = FALSE,
  auth = auth_current()
)
```

## Arguments

- path:

  Path to the settings file.

- overwrite:

  Whether to replace an existing file.

- description:

  Optional free text saved in the file, for people.

- auth:

  Authentication strategy (see
  [auth_strategies](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)).
  Defaults to
  [`auth_current()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md).

- x:

  A path to a settings file, or the result of
  [`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.html).

- apply:

  Which of the file's two sets of settings to apply: `"changes"` (the
  default), what was changed from the database's defaults, or `"full"`,
  the version and filters of every table as they were when the file was
  written.

- strict:

  If `TRUE`, refuse a file that does not match the database (unknown
  tables, versions or filter values, or columns filtered by default that
  the file's filters would leave unfiltered), rather than warn. Needs a
  database to check against.

## Value

`write_codeminer_settings()` returns `path` invisibly.
`use_codeminer_settings()` returns the previous values of the four
options invisibly, so `options(old)` restores them.

## Details

- `write_codeminer_settings()` saves the session's settings. The file's
  provenance records the API's host (never its full URL) as the source,
  and the build of the database it serves.

- [`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.html)
  reads and checks a file without changing the session. It needs no
  database, so it is codeminer's own, re-exported.

- `use_codeminer_settings()` sets the options from a file, checking it
  against the API's tables and reporting when the file was written
  against another build of the database.

The files are the same as codeminer writes, so a file written against
the API can be used with a local database and the other way round. See
[`codeminer::write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.html)
for the format, what `apply` and `strict` do, and
[`vignette("settings-files", package = "codeminer")`](https://codeminer-io.github.io/codeminer/articles/settings-files.html).

## See also

[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer.api/reference/codeminer_config_app.md)
saves and loads the same files in an app;
[`get_database_description()`](https://codeminer-io.github.io/codeminer.api/reference/get_database_description.md)
for the build of the API's database.

## Examples

``` r
if (FALSE) { # \dontrun{
options(codeminer.api.url = "https://example.org/api")
write_codeminer_settings("settings.json")

# In a recipe's setup block
use_codeminer_settings("settings.json")

# Exactly as the file was written, whatever "latest" now means
use_codeminer_settings("settings.json", apply = "full")
} # }
```
