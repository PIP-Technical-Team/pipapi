# Get function names on the call stack

Walks [`sys.calls()`](https://rdrr.io/r/base/sys.parent.html) and
returns a character vector of function name strings. Handles
[`do.call()`](https://rdrr.io/r/base/do.call.html) specially by peeking
at the next frame.

## Usage

``` r
get_caller_names()
```

## Value

character vector of call names (invisibly)
