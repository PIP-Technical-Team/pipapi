# Aggregate by predefined groups

Aggregate by predefined groups

## Usage

``` r
pip_aggregate_by(df, country = "ALL", group_by = "wb", return_cols = NULL)
```

## Arguments

- df:

  data.frame: Response from
  [`fg_pip_old()`](https://pip-technical-team.github.io/pipapi/reference/fg_pip_old.md)
  or
  [`rg_pip()`](https://pip-technical-team.github.io/pipapi/reference/rg_pip.md).

- country:

  character: Selected countries / regions

- group_by:

  character: Grouping variable (default is "wb")

- return_cols:

  list: lkup\$return_cols\$pip_grp object. Controls returned columns
