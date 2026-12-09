# Add aggregate medians

For lineup years all medians are set to NA; for survey years the
existing median is preferred and missing values are filled from the spr
table.

## Usage

``` r
add_agg_medians(df, fill_gaps, data_dir)
```

## Arguments

- df:

  data frame from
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
