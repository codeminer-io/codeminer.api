.onLoad <- function(libname, pkgname) {
  # No option defaults are set here: the API URL falls back to the
  # CODEMINER_BASE_URL environment variable and then to the local default
  # (see api_url()), which a pre-set option would shadow.
  invisible()
}
