# Run the CodeMiner API

Start the CodeMiner API server in either foreground or background mode.
The API exposes CodeMiner functionality as REST endpoints.

## Usage

``` r
run_codeminer_api(
  host = "127.0.0.1",
  port = 8000,
  background = FALSE,
  docs = TRUE,
  quiet = FALSE,
  timeout = 60,
  log_file = NULL,
  ...
)
```

## Arguments

- host:

  Host address (default "127.0.0.1")

- port:

  Port number (default 8000)

- background:

  Logical. Run API in the background? (default FALSE) When TRUE, returns
  a process handle that can be used to manage the server.

- docs:

  Logical. Should Swagger docs be enabled? (default TRUE)

- quiet:

  Logical. Suppress startup messages? (default FALSE)

- timeout:

  In background mode, how many seconds to wait for the server to answer
  its `/health` endpoint before giving up (default 60).

- log_file:

  In background mode, a file to write the server's log to, so that it
  can be read at any time and is kept after the server stops. An
  existing file is replaced. With the default, `NULL`, the log is read
  through the process handle (see Background Mode).

- ...:

  Additional arguments passed to
  [`plumber::pr_run()`](https://www.rplumber.io/reference/pr_run.html)

## Value

- In foreground mode: Blocks until server is stopped (Ctrl+C)

- In background mode: Returns invisibly a
  [callr::r_bg](https://callr.r-lib.org/reference/r_bg.html) process
  object

## Background Mode

When `background = TRUE`, the function waits until the server answers
its `/health` endpoint, so queries can be sent as soon as it returns. If
the process dies, or the server does not answer within `timeout`
seconds, it stops the process and gives an error that includes the
server's output.

The process handle it returns has these methods:

- `$is_alive()` - Check if the server is still running

- `$kill()` - Stop the server

- `$get_pid()` - Get the process ID

- `$read_output()` - Read server output

- `$read_error()` - Read the server's log

`$read_error()` returns what the server has written since it was last
called, and each line can be read only once. To keep the whole log, give
`log_file`: the log then goes to that file, and `$read_error()` is not
available.

## Environment Variables

The `CODEMINER_DB_PATH` environment variable must be set to the path of
your CodeMiner database. The value from the parent session is passed
explicitly to the background process. Project-level `.Renviron` files
are intentionally not loaded in the background process, so the value you
set via [`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html) in your
interactive session always takes precedence.

## Background mode runs the installed package

With `background = TRUE` the server runs in a fresh R session (via
[`callr::r_bg()`](https://callr.r-lib.org/reference/r_bg.html)) that
loads the **installed** `codeminer.api` — it does not pick up
`devtools::load_all()` or other uninstalled source edits. After changing
an endpoint or the router, reinstall (`R CMD INSTALL .` /
`devtools::install()`) before the change takes effect in background
mode. This is also why integration tests that drive a background server
test the installed build; CI installs the package first, so it is
unaffected.

## Examples

``` r
if (FALSE) { # \dontrun{
# Start in foreground (blocks until Ctrl+C)
run_codeminer_api()

# Start in background
bg <- run_codeminer_api(background = TRUE)

# Check if it's running
bg$is_alive()

# Stop the server
bg$kill()

# Custom host and port
run_codeminer_api(host = "0.0.0.0", port = 9000)
} # }
```
