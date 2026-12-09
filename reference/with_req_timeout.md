# Evaluate an expression with a timeout

Wraps
[`R.utils::withTimeout()`](https://henrikbengtsson.github.io/R.utils/reference/withTimeout.html)
but returns a structured failure object instead of stopping the whole
process. This allows
[`safe_endpoint()`](https://pip-technical-team.github.io/pipapi/reference/safe_endpoint.md)
to handle timeouts like normal errors without killing the API process.

## Usage

``` r
with_req_timeout(
  expr,
  secs = as.numeric(Sys.getenv("PLUMBER_REQ_TIMEOUT", "150"))
)
```

## Arguments

- expr:

  Expression to evaluate.

- secs:

  Timeout in seconds (default: from env var `PLUMBER_REQ_TIMEOUT`, or
  150 if unset).

## Value

Result of `expr` if it finishes in time; otherwise a list with
`ok = FALSE`, `error = "timeout"`, and `elapsed` seconds.
