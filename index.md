# codeminer.api

`codeminer.api` provides a REST API wrapper for the
[`codeminer`](https://github.com/codeminer-io/codeminer) package,
enabling access to clinical code mappings through HTTP endpoints. It
also provides R client functions with the same names as the `codeminer`
query functions, which run each query on an API server.

The documentation website is at
<https://codeminer-io.github.io/codeminer.api/>.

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
```

## Choosing query settings

[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer.api/reference/codeminer_config_app.md)
opens a small Shiny app for choosing the table versions and column
filters that queries use, from what the API server’s database registers.
It applies your choices to the session and gives the
[`options()`](https://rdrr.io/r/base/options.html) call to keep them in
a script.

``` r

codeminer_config_app()
```

## Settings files

A settings file saves those choices as JSON, to keep with a project’s
recipes or share with a colleague.
[`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
and
[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
work as in `codeminer`, but check the settings against the tables the
API serves, and record the API’s host and the build of its database:

``` r

options(codeminer.lookup_version = c("ICD-10" = "UKB v4"))
path <- tempfile(fileext = ".json")
write_codeminer_settings(path, description = "Asthma codelist")
read_codeminer_settings(path)
#> <codeminer_settings>
#> Description: Asthma codelist
#> Settings as set:
#>   lookup_version: ICD-10 = UKB v4
#> Resolved: versions for 21 tables (applied with `pinned = TRUE`)
#> Written 2026-12-09T13:36:46Z from 127.0.0.1:8888 with codeminer 0.2.0

# In a recipe's setup block
use_codeminer_settings(path)

# Exactly as the file was written, whatever "latest" now means
use_codeminer_settings(path, pinned = TRUE)
```

[`get_database_description()`](https://codeminer-io.github.io/codeminer.api/reference/get_database_description.md)
returns the build of the API’s database.

## Authenticated requests

If the API server you are calling requires authentication, configure a
strategy once per session (or via `CODEMINER_DEV_USER` for development
servers) and the regular helpers attach the appropriate headers
automatically. See
[`vignette("authenticated-requests")`](https://codeminer-io.github.io/codeminer.api/articles/authenticated-requests.md)
for the full walkthrough, including how to plug in custom auth schemes
via
[`auth_custom()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md).

## Learn More

See
[`vignette("codeminer.api")`](https://codeminer-io.github.io/codeminer.api/articles/codeminer.api.md)
for detailed documentation including:

- Background vs foreground modes
- API endpoint reference
- Process management
- Troubleshooting guide
- Production deployment tips

## API Endpoints

Each query endpoint takes a `POST` request with a JSON body, and has a
client function of the same name:

- **Codes:**
  [`DESCRIPTION()`](https://codeminer-io.github.io/codeminer.api/reference/DESCRIPTION.md),
  [`CODES()`](https://codeminer-io.github.io/codeminer.api/reference/CODES.md),
  [`CODES_LIKE()`](https://codeminer-io.github.io/codeminer.api/reference/CODES_LIKE.md)
- **Hierarchy:**
  [`CHILDREN()`](https://codeminer-io.github.io/codeminer.api/reference/CHILDREN.md),
  [`N_CHILDREN()`](https://codeminer-io.github.io/codeminer.api/reference/N_CHILDREN.md),
  [`PARENTS()`](https://codeminer-io.github.io/codeminer.api/reference/PARENTS.md),
  [`N_PARENTS()`](https://codeminer-io.github.io/codeminer.api/reference/N_PARENTS.md),
  [`get_relationship_tree()`](https://codeminer-io.github.io/codeminer.api/reference/get_relationship_tree.md)
- **Attributes:**
  [`ATTRIBUTES_FOR()`](https://codeminer-io.github.io/codeminer.api/reference/ATTRIBUTES_FOR.md),
  [`HAS_ATTRIBUTES()`](https://codeminer-io.github.io/codeminer.api/reference/HAS_ATTRIBUTES.md)
- **Relationships:**
  [`RELATIONSHIP_TYPES()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES.md),
  [`RELATIONSHIP_TYPES_FROM()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES_FROM.md),
  [`RELATIONSHIP_TYPES_TO()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES_TO.md)
- **Mapping:**
  [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md)
- **Database:**
  [`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer.api/reference/get_codeminer_metadata.md),
  [`get_database_description()`](https://codeminer-io.github.io/codeminer.api/reference/get_database_description.md),
  [`check_api_connection()`](https://codeminer-io.github.io/codeminer.api/reference/check_api_connection.md)

`GET /__docs__/` serves interactive API documentation (Swagger UI).
