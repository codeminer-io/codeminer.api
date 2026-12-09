# Run CodeMiner API in foreground mode (internal)

Internal function that validates environment and launches the API
server. This is called by
[`run_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/run_codeminer_api.md)
and by background processes via
[`callr::r_bg()`](https://callr.r-lib.org/reference/r_bg.html). Users
should call
[`run_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/run_codeminer_api.md)
instead.

## Usage

``` r
run_codeminer_api_foreground(
  host = "127.0.0.1",
  port = 8000,
  docs = TRUE,
  quiet = FALSE,
  ...
)
```

## Arguments

- host:

  Host address (default "127.0.0.1")

- port:

  Port number (default 8000)

- docs:

  Logical. Should Swagger docs be enabled? (default TRUE)

- quiet:

  Logical. Suppress startup messages? (default FALSE)

- ...:

  Additional arguments passed to
  [`plumber::pr_run()`](https://www.rplumber.io/reference/pr_run.html)

## Value

Does not return in normal operation (blocks until server stops)
