# Add chunked DESCRIPTION endpoint to API router

Adds a POST endpoint at `/DESCRIPTION_CHUNK` that wraps
[`codeminer::DESCRIPTION_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION_CHUNK.html) -
a bounded variant of `/DESCRIPTION` that scans only one `rowid` range
per call, for callers that need to keep each request small (e.g. to stay
under a network-layer timeout) by making repeated calls with the
returned cursor instead of one unbounded call.

## Usage

``` r
add_description_chunk_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
