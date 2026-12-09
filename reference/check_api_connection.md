# Check if CodeMiner API is available

Tests connection to the CodeMiner API by calling the /health endpoint.
Provides diagnostic information about the connection status.

## Usage

``` r
check_api_connection(url = api_url())
```

## Arguments

- url:

  Character. API base URL. Defaults to the `codeminer.api.url` option,
  else the `CODEMINER_BASE_URL` environment variable, else
  `http://127.0.0.1:8000`.

## Value

Invisibly returns `TRUE` if API is reachable, `FALSE` otherwise. Also
prints diagnostic messages.

## Examples

``` r
if (FALSE) { # \dontrun{
# Check default API
check_api_connection()

# Check custom URL
check_api_connection("http://myserver:9000")
} # }
```
