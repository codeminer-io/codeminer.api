# Add RELATIONSHIP_TYPES_TO endpoint to API router

Adds a POST endpoint at `/RELATIONSHIP_TYPES_TO` that wraps
[`codeminer::RELATIONSHIP_TYPES_TO()`](https://codeminer-io.github.io/codeminer/reference/relationship_types.html).

## Usage

``` r
add_relationship_types_to_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
