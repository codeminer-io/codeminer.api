# Add N_PARENTS endpoint to API router

Adds a POST endpoint at `/N_PARENTS` that wraps
[`codeminer::N_PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html).

## Usage

``` r
add_n_parents_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
