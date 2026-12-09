# Wrap a Plumber endpoint with standardized error handling

`safe_endpoint()` wraps an endpoint handler in a `tryCatch`, ensuring
consistent error handling across the API. On success, the original
handler's result is returned. On error, a structured JSON object is
returned with useful metadata (status, message, request ID, endpoint),
and optionally additional debug details.

## Usage

``` r
safe_endpoint(fun, endpoint, debug = NULL)
```

## Arguments

- fun:

  A function `(req, res)` containing the endpoint logic. This is where
  you parse request arguments and call the relevant internal functions.

- endpoint:

  Character string giving the endpoint path (e.g., `"/api/v1/pip"`).
  Used in error payloads so clients know which endpoint failed.

- debug:

  Logical; if `NULL` (default), inherits from the environment variable
  `PIPAPI_DEBUG`. When `TRUE`, include extended diagnostic details in
  the error response.

## Value

A function `(req, res)` suitable for use in Plumber routes. On error,
sets `res$status <- 500` and returns a JSON object with:

- error:

  A short description ("Error in /api/v1/...")

- message:

  Either the actual error message (debug mode) or
  `"Internal Server Error"`

- request_id:

  The Plumber request ID, if available

- endpoint:

  The endpoint string supplied

- class:

  Error class (debug mode only)

- call:

  The call that generated the error (debug mode only)

- query:

  The query parameters (debug mode only)

- trace:

  Traceback captured by
  [`rlang::trace_back()`](https://rlang.r-lib.org/reference/trace_back.html)
  (debug mode only)

## Details

Debug mode can be enabled by either:

- Passing `debug = TRUE` explicitly, or

- Setting the environment variable `PIPAPI_DEBUG=TRUE`.

When debug mode is active, the error payload also includes the error
class, call, query parameters, and a truncated traceback.

## Examples

``` r
if (FALSE) { # \dontrun{
# Example: wrap a handler for /api/v1/pip
#* @get /api/v1/pip
function(req, res) {
  safe_endpoint(function(req, res) {
    params <- req$argsQuery
    params$lkup <- lkups$versions_paths[[req$argsQuery$version]]
    params$version <- NULL
    do.call(pipapi::ui_pip, params)
  }, endpoint = "/api/v1/pip")(req, res)
}
} # }
```
