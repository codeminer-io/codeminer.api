# Add get_relationship_tree endpoint to API router

Adds a POST endpoint at `/get_relationship_tree` that wraps
[`codeminer::get_relationship_tree()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_tree.html).
Returns a `list(nodes, edges)` for the (optionally descendant-expanded)
code set.

## Usage

``` r
add_get_relationship_tree_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
