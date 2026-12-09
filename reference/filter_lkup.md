# Filter aggregate distributions when popshare is active

The popshare option is not supported for aggregate distributions.

## Usage

``` r
filter_lkup(metadata, popshare)
```

## Arguments

- metadata:

  data.frame: Output of
  [`subset_lkup()`](https://pip-technical-team.github.io/pipapi/reference/subset_lkup.md)

- popshare:

  numeric: popshare value passed to
  [`pip()`](https://pip-technical-team.github.io/pipapi/reference/pip.md)

## Value

data.frame
