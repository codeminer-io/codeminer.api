# Add CHILDREN endpoint to API router

Adds a POST endpoint at `/CHILDREN` that wraps
[`codeminer::CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html).

## Usage

``` r
add_children_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
