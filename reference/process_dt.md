# Apply FGT computation across groups in a data.table

Splits `dt` by `id_var` and `reporting_level`, then calls
[`compute_fgt_dt()`](https://pip-technical-team.github.io/pipapi/reference/compute_fgt_dt.md)
on each group for the given `povlines`.

## Usage

``` r
process_dt(dt, povline, mean_and_med = FALSE, id_var = "file")
```

## Arguments

- dt:

  data.table: survey data with `welfare`, `weight`, and `id_var`
  columns.

- povline:

  numeric: vector of poverty lines to evaluate.

- mean_and_med:

  logical: if `TRUE`, include `mean`, `median`, `country_code`, and
  `reporting_year` in the output. Default `FALSE`.

- id_var:

  character: name of the grouping id column. Default `"file"`.

## Value

data.table with FGT0, FGT1, FGT2, and watts columns (plus id and
optional summary stats), one row per poverty line per group.
