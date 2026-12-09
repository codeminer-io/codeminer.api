# Add RELATIONSHIP_TYPES endpoint to API router

Adds a POST endpoint at `/RELATIONSHIP_TYPES` that wraps
[`codeminer::RELATIONSHIP_TYPES()`](https://codeminer-io.github.io/codeminer/reference/relationship_types.html)
— lists the relationship types in a code type's relationship table,
optionally filtered by a description `pattern`.

## Usage

``` r
add_relationship_types_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
