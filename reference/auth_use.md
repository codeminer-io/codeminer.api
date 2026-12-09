# Configure session-wide authentication

`auth_use()` sets the auth strategy used by all `codeminer.api` helpers
for the rest of the R session. `auth_clear()` removes any session-wide
setting, falling back to
[`default_auth()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md).

## Usage

``` r
auth_use(strategy)

auth_clear()
```

## Arguments

- strategy:

  A strategy created by
  [`auth_none()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md),
  [`auth_dev_user()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md),
  [`auth_custom()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md),
  or any function with the same shape.

## Value

`auth_use()` returns the strategy invisibly. `auth_clear()` returns
`NULL` invisibly.

## Details

Per-call overrides via the `auth` parameter on each helper still take
precedence over the session-wide setting.

## Examples

``` r
if (FALSE) { # \dontrun{
auth_use(auth_dev_user("alice"))
DESCRIPTION(pattern = "asthma")  # uses alice for the rest of the session

auth_clear()  # back to default
} # }
```
