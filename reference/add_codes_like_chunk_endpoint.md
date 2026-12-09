# Add chunked CODES_LIKE endpoint to API router

Adds a POST endpoint at `/CODES_LIKE_CHUNK` that wraps
[`codeminer::CODES_LIKE_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_LIKE_CHUNK.html) -
a bounded variant of `/CODES_LIKE`. See
[`add_description_chunk_endpoint()`](https://codeminer-io.github.io/codeminer.api/reference/add_description_chunk_endpoint.md)
for the chunking rationale.

## Usage

``` r
add_codes_like_chunk_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
