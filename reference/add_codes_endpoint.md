# Add CODES endpoint to API router

Adds a POST endpoint at `/CODES` that wraps
[`codeminer::CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.html).

## Usage

``` r
add_codes_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
