# Get valid query parameter values Get vector of accepted query parameter values for the API

Get valid query parameter values Get vector of accepted query parameter
values for the API

## Usage

``` r
get_param_values(
  lkup,
  version,
  endpoint = c("all", "aux", "pip", "pip-grp", "pip-info", "valid-params")
)
```

## Arguments

- lkup:

  list: A list of lkup tables

- version:

  character: Data version. Defaults to most recent version.

- endpoint:

  character: the endpoint for which to return valid parameters
