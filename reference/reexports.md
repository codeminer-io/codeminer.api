# Functions re-exported from codeminer

These work the same way whether queries run locally through `codeminer`
or over the API through this package, because they read and write the
shared `codeminer.*` options that the client functions default from.

## Details

- [`codeminer::with_type()`](https://codeminer-io.github.io/codeminer/reference/with_type.html)
  sets `codeminer.code_type` and `codeminer.map_to` for the duration of
  an expression.

- [`codeminer::with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.html)
  sets `codeminer.col_filters` for the duration of an expression,
  merging its entries into the current value by table key.

- [`codeminer::read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.html)
  reads and checks a settings file without changing the session (see
  [settings_file](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)).
