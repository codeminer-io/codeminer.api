# Add database endpoint to API router

Adds a GET endpoint at `/database` that describes the build of the
database the API serves: the `_db_metadata` record's `built_at`,
`schema_version`, `built_with_codeminer_version` and `built_with_sha`.
Fields the database does not record are left out.

## Usage

``` r
add_database_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
