# create_etag_header

helper function that creates a unique hash of code + data this hash
value will be used as the value of the etag header to facilitate caching
of PIP API responses

## Usage

``` r
create_etag_header(req, lkups)
```

## Arguments

- req:

  R6 object: Plumber API request

- lkups:

  list: pipapi master lkups

## Value

character
