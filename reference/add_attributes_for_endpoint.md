# Add ATTRIBUTES_FOR endpoint to API router

Adds a POST endpoint at `/ATTRIBUTES_FOR` that wraps
[`codeminer::ATTRIBUTES_FOR()`](https://codeminer-io.github.io/codeminer/reference/attributes.html).

## Usage

``` r
add_attributes_for_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
