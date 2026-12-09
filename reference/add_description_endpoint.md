# Add DESCRIPTION endpoint to API router

Adds a POST endpoint at `/DESCRIPTION` that wraps
[`codeminer::DESCRIPTION()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION.html).

## Usage

``` r
add_description_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
