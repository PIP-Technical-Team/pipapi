# Classify surveys by distribution type

Uses framework data to classify each survey year as micro, group,
imputed, or mixed. For lineup years, mixed classification is applied
when a reporting year spans surveys of different types.

## Usage

``` r
add_distribution_type(df, lkup, fill_gaps)
```

## Arguments

- df:

  data frame from
  [`fg_pip()`](https://pip-technical-team.github.io/pipapi/reference/fg_pip.md)
  or
  [`rg_pip()`](https://pip-technical-team.github.io/pipapi/reference/rg_pip.md)

- lkup:

  list: lookup table

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

## Value

data.table
