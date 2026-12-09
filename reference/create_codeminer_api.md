# Create CodeMiner API router

Constructs a plumber API router with all CodeMiner endpoints attached.
This function composes the API by calling individual endpoint helper
functions.

## Usage

``` r
create_codeminer_api()
```

## Value

A plumber router object with all endpoints configured

## Details

This function is primarily used internally by
[`run_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/run_codeminer_api.md),
but is exported so it can be accessed by background processes and for
advanced users who want to customize the API setup.
