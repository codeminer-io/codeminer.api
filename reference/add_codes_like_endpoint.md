# Add CODES_LIKE endpoint to API router

Adds a POST endpoint at `/CODES_LIKE` that wraps
[`codeminer::CODES_LIKE()`](https://codeminer-io.github.io/codeminer/reference/CODES.html).

## Usage

``` r
add_codes_like_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
