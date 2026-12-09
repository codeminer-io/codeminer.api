# Authentication strategies

A strategy is a function that receives an
[`httr2::request`](https://httr2.r-lib.org/reference/request.html) and
returns a (possibly modified) request. It is applied immediately before
the request is performed, with URL and body already set, so strategies
may modify any aspect of the request.

## Usage

``` r
auth_none()

auth_dev_user(user_id = Sys.getenv("CODEMINER_DEV_USER", ""))

auth_custom(fn, description = "Custom auth strategy")
```

## Arguments

- user_id:

  Character. User identifier sent in the `X-Dev-User` header. Defaults
  to the value of the `CODEMINER_DEV_USER` environment variable.

- fn:

  Function. Takes an
  [`httr2::request`](https://httr2.r-lib.org/reference/request.html) and
  returns a (possibly modified)
  [`httr2::request`](https://httr2.r-lib.org/reference/request.html).

- description:

  Character. Human-readable description of the strategy, shown by
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`auth_describe()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md).

## Value

A function with class `codeminer_auth` that takes an
[`httr2::request`](https://httr2.r-lib.org/reference/request.html) and
returns a (possibly modified)
[`httr2::request`](https://httr2.r-lib.org/reference/request.html).

## Details

`auth_none()` returns a strategy that leaves the request unchanged.

`auth_dev_user()` attaches an `X-Dev-User` header. Only useful when the
server is running with `CODEMINER_DEV_AUTH=1` (development setups).

`auth_custom()` wraps an arbitrary user-supplied request-modifier
function as a strategy with metadata. Use this to plug in auth schemes
(bearer tokens fetched from a separate auth service, signed requests,
etc.) that the package does not ship built-in. See
[`vignette("authenticated-requests")`](https://codeminer-io.github.io/codeminer.api/articles/authenticated-requests.md)
for worked examples.

## See also

[`auth_use()`](https://codeminer-io.github.io/codeminer.api/reference/auth_use.md)
to set a strategy session-wide;
[`auth_current()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md)
and
[`auth_describe()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md)
to introspect.

## Examples

``` r
if (FALSE) { # \dontrun{
# Attach X-Dev-User: alice to outgoing requests for this session
auth_use(auth_dev_user("alice"))
DESCRIPTION(pattern = "asthma")

# Custom strategy: bearer token from an env var
auth_use(auth_custom(
  function(req) httr2::req_auth_bearer_token(req, Sys.getenv("MY_TOKEN")),
  description = "Bearer token from MY_TOKEN env var"
))
} # }
```
