# Add MAP endpoint to API router

Adds a POST endpoint at `/MAP` that wraps
[`codeminer::MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.html).

## Usage

``` r
add_map_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
