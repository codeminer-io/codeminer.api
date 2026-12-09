# Inspect the active authentication strategy

`auth_current()` returns the strategy that the next API call would use:
the session-wide setting from
[`auth_use()`](https://codeminer-io.github.io/codeminer.api/reference/auth_use.md)
if set, otherwise the result of `default_auth()`.

## Usage

``` r
auth_current()

auth_describe(strategy = auth_current())

default_auth()
```

## Arguments

- strategy:

  A strategy. Defaults to `auth_current()`.

## Value

`auth_current()` and `default_auth()` return a strategy.
`auth_describe()` returns a character string.

## Details

`auth_describe()` returns the human-readable description string for a
strategy. Useful for debugging "why is my call returning 401?".

`default_auth()` is the fallback resolver. It returns
[`auth_dev_user()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)
if `CODEMINER_DEV_USER` is set, otherwise
[`auth_none()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md).

## Examples

``` r
if (FALSE) { # \dontrun{
auth_current()
auth_describe()
} # }
```
