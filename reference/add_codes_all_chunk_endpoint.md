# Add chunked "all codes of a type" endpoint to API router

Adds a POST endpoint at `/CODES_ALL_CHUNK` that wraps
[`codeminer::CODES_ALL_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_ALL_CHUNK.html) -
a bounded variant of `CODES("all", ...)`. See
[`add_description_chunk_endpoint()`](https://codeminer-io.github.io/codeminer.api/reference/add_description_chunk_endpoint.md)
for the chunking rationale.

## Usage

``` r
add_codes_all_chunk_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
