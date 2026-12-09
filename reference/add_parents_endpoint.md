# Add PARENTS endpoint to API router

Adds a POST endpoint at `/PARENTS` that wraps
[`codeminer::PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.html).

## Usage

``` r
add_parents_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
