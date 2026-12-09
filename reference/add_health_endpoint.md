# Add health check endpoint to API router

Adds a GET endpoint at `/health` that returns API status information.
This is a lightweight endpoint for checking if the API is running.

## Usage

``` r
add_health_endpoint(pr)
```

## Arguments

- pr:

  A plumber router object

## Value

The modified plumber router
