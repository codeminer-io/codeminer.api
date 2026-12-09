# Add N_CHILDREN endpoint to API router

Adds a POST endpoint at `/N_CHILDREN` that wraps
[`codeminer::N_CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html).

## Usage

``` r
add_n_children_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
