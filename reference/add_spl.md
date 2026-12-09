# Add Shared Prosperity Line indicators

Add Shared Prosperity Line indicators

## Usage

``` r
add_spl(df, fill_gaps, data_dir)
```

## Arguments

- df:

  data frame inside
  [`fg_pip()`](https://pip-technical-team.github.io/pipapi/reference/fg_pip.md)
  or
  [`rg_pip()`](https://pip-technical-team.github.io/pipapi/reference/rg_pip.md)

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

- data_dir:

  character: Directory path of auxiliary data (lkup\$data_root)

## Value

data.table
