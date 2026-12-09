# Add RELATIONSHIP_TYPES_FROM endpoint to API router

Adds a POST endpoint at `/RELATIONSHIP_TYPES_FROM` that wraps
[`codeminer::RELATIONSHIP_TYPES_FROM()`](https://codeminer-io.github.io/codeminer/reference/relationship_types.html).

## Usage

``` r
add_relationship_types_from_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
