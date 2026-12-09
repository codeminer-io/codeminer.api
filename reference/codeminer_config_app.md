# Choose table versions and column filters for API queries in an app

Opens
[`codeminer::codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.html)
with the tables the API serves, read from its `/metadata` endpoint, and
the API's host in the header. Settings files saved from the app record
the API's host and the build of the database it serves (see
[`get_database_description()`](https://codeminer-io.github.io/codeminer.api/reference/get_database_description.md)).
The app sets the `codeminer.lookup_version`,
`codeminer.relationship_version`, `codeminer.map_version` and
`codeminer.col_filters` options, which the client functions read, so its
choices apply to every later query in the session.

## Usage

``` r
codeminer_config_app(launch = interactive(), auth = auth_current())
```

## Arguments

- launch:

  If `TRUE` (the default in an interactive session), run the app. If
  `FALSE`, return it without running it.

- auth:

  Authentication strategy (see
  [auth_strategies](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)).
  Defaults to
  [`auth_current()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md).

## Value

As for
[`codeminer::codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.html):
when `launch` is `TRUE`, the
[`options()`](https://rdrr.io/r/base/options.html) call for the
session's settings as a string, invisibly; otherwise the app.

## Details

See
[`codeminer::codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.html)
for what the app shows and how to use it. Run it from the console of the
R session you want to configure. Requires the shiny package.

## Examples

``` r
if (FALSE) { # \dontrun{
options(codeminer.api.url = "https://example.org/api")
codeminer_config_app()
} # }
```
