# Add HAS_ATTRIBUTES endpoint to API router

Adds a POST endpoint at `/HAS_ATTRIBUTES` that wraps
[`codeminer::HAS_ATTRIBUTES()`](https://codeminer-io.github.io/codeminer/reference/attributes.html).

## Usage

``` r
add_has_attributes_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
