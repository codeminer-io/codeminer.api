# Package index

## Running the API

- [`run_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/run_codeminer_api.md)
  : Run the CodeMiner API
- [`create_codeminer_api()`](https://codeminer-io.github.io/codeminer.api/reference/create_codeminer_api.md)
  : Create CodeMiner API router
- [`check_api_connection()`](https://codeminer-io.github.io/codeminer.api/reference/check_api_connection.md)
  : Check if CodeMiner API is available

## Client: codelist queries

Each function runs the `codeminer` function of the same name on an API
server.

- [`DESCRIPTION()`](https://codeminer-io.github.io/codeminer.api/reference/DESCRIPTION.md)
  : Search for codes that match a description
- [`CODES()`](https://codeminer-io.github.io/codeminer.api/reference/CODES.md)
  : Look up descriptions for clinical codes
- [`CODES_LIKE()`](https://codeminer-io.github.io/codeminer.api/reference/CODES_LIKE.md)
  : Look up descriptions for clinical codes
- [`CHILDREN()`](https://codeminer-io.github.io/codeminer.api/reference/CHILDREN.md)
  : Retrieve parent or child codes
- [`PARENTS()`](https://codeminer-io.github.io/codeminer.api/reference/PARENTS.md)
  : Retrieve parent or child codes
- [`N_CHILDREN()`](https://codeminer-io.github.io/codeminer.api/reference/N_CHILDREN.md)
  : Retrieve parent or child codes
- [`N_PARENTS()`](https://codeminer-io.github.io/codeminer.api/reference/N_PARENTS.md)
  : Retrieve parent or child codes
- [`MAP()`](https://codeminer-io.github.io/codeminer.api/reference/MAP.md)
  : Map clinical codes from one coding system to another
- [`get_relationship_tree()`](https://codeminer-io.github.io/codeminer.api/reference/get_relationship_tree.md)
  : Build a flat nodes/edges tree view for a set of codes

## Client: attributes and relationship types

- [`ATTRIBUTES_FOR()`](https://codeminer-io.github.io/codeminer.api/reference/ATTRIBUTES_FOR.md)
  : Get attributes or codes with attributes
- [`HAS_ATTRIBUTES()`](https://codeminer-io.github.io/codeminer.api/reference/HAS_ATTRIBUTES.md)
  : Get attributes or codes with attributes
- [`RELATIONSHIP_TYPES()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES.md)
  : Relationship types
- [`RELATIONSHIP_TYPES_FROM()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES_FROM.md)
  : Relationship types
- [`RELATIONSHIP_TYPES_TO()`](https://codeminer-io.github.io/codeminer.api/reference/RELATIONSHIP_TYPES_TO.md)
  : Relationship types

## Client: metadata and settings

- [`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer.api/reference/get_codeminer_metadata.md)
  : Get CodeMiner database metadata
- [`get_database_description()`](https://codeminer-io.github.io/codeminer.api/reference/get_database_description.md)
  : Describe the database the API serves
- [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer.api/reference/codeminer_config_app.md)
  : Choose table versions and column filters for API queries in an app
- [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer.api/reference/settings_file.md)
  : Save and load query settings for API queries

## Authentication

- [`auth_use()`](https://codeminer-io.github.io/codeminer.api/reference/auth_use.md)
  [`auth_clear()`](https://codeminer-io.github.io/codeminer.api/reference/auth_use.md)
  : Configure session-wide authentication
- [`auth_current()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md)
  [`auth_describe()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md)
  [`default_auth()`](https://codeminer-io.github.io/codeminer.api/reference/auth_current.md)
  : Inspect the active authentication strategy
- [`auth_none()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)
  [`auth_dev_user()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)
  [`auth_custom()`](https://codeminer-io.github.io/codeminer.api/reference/auth_strategies.md)
  : Authentication strategies
