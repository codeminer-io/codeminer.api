# Add metadata endpoint to API router

Adds a GET endpoint at `/metadata` that wraps
[`codeminer::get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.html).
Returns metadata about available lookup, mapping, and relationship
tables in the database.

## Usage

``` r
add_metadata_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
