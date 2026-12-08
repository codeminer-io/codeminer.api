
<!-- README.md is generated from README.Rmd. Please edit that file -->

# codeminer.api <a href="https://codeminer-io.github.io/codeminer.api/"><img src="man/figures/logo.png" align="right" height="139" alt="codeminer.api website" /></a>

<!-- badges: start -->

<!-- badges: end -->

`codeminer.api` provides a REST API wrapper for the
[`codeminer`](https://github.com/codeminer-io/codeminer) package,
enabling access to clinical code mappings through HTTP endpoints. It
also provides R client functions with the same names as the `codeminer`
query functions, which run each query on an API server.

## Installation

Install from GitHub:

``` r
# install.packages("pak")
pak::pak("codeminer-io/codeminer.api")
```

## Quick Start

``` r
library(codeminer.api)

# Set up database path
Sys.setenv(CODEMINER_DB_PATH = "path/to/database.duckdb")

# Start API server
run_codeminer_api()
```

Visit `http://127.0.0.1:8000/__docs__/` for interactive API
documentation.

## Example with Dummy Data

``` r
library(codeminer.api)

# Create temporary database
db_path <- tempfile(fileext = ".duckdb")
codeminer::create_dummy_database(db_path)
Sys.setenv(CODEMINER_DB_PATH = db_path)

# Start API in background
bg <- run_codeminer_api(background = TRUE, port = 8888, quiet = TRUE)

# Point the client functions at it
options(codeminer.api.url = "http://127.0.0.1:8888")
```

``` r
# Query the API
DESCRIPTION("asthma", type = "ICD-10")
#> # A tibble: 5 × 3
#>   code  description                   code_type
#>   <chr> <chr>                         <chr>    
#> 1 J45   Asthma                        ICD-10   
#> 2 J450  Predominantly allergic asthma ICD-10   
#> 3 J451  Nonallergic asthma            ICD-10   
#> 4 J458  Mixed asthma                  ICD-10   
#> 5 J459  Asthma, unspecified           ICD-10

# Stop server
bg$kill()
#> [1] TRUE
```

## Choosing query settings

`codeminer_config_app()` opens a small Shiny app for choosing the table
versions and column filters that queries use, from what the API server’s
database registers. It applies your choices to the session and gives the
`options()` call to keep them in a script.

``` r
codeminer_config_app()
```

## Authenticated requests

If the API server you are calling requires authentication, configure a
strategy once per session (or via `CODEMINER_DEV_USER` for development
servers) and the regular helpers attach the appropriate headers
automatically. See `vignette("authenticated-requests")` for the full
walkthrough, including how to plug in custom auth schemes via
`auth_custom()`.

## Learn More

See `vignette("codeminer.api")` for detailed documentation including:

- Background vs foreground modes
- API endpoint reference
- Process management
- Troubleshooting guide
- Production deployment tips

## API Endpoints

Each query endpoint takes a `POST` request with a JSON body, and has a
client function of the same name:

- **Codes:** `DESCRIPTION()`, `CODES()`, `CODES_LIKE()`
- **Hierarchy:** `CHILDREN()`, `N_CHILDREN()`, `PARENTS()`,
  `N_PARENTS()`, `get_relationship_tree()`
- **Attributes:** `ATTRIBUTES_FOR()`, `HAS_ATTRIBUTES()`
- **Relationships:** `RELATIONSHIP_TYPES()`,
  `RELATIONSHIP_TYPES_FROM()`, `RELATIONSHIP_TYPES_TO()`
- **Mapping:** `MAP()`
- **Database:** `get_codeminer_metadata()`, `check_api_connection()`

`GET /__docs__/` serves interactive API documentation (Swagger UI).
