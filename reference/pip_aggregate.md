# Calculate estimates for aggregates different to the official regional aggregation

Calculate estimates for aggregates different to the official regional
aggregation

## Usage

``` r
pip_aggregate(df, by = NULL, return_cols)
```

## Arguments

- df:

  data.table from `pip_fg()`

- by:

  character: Additional variable to use in `by` when doing the
  aggregations. Default is `NULL`, but it should be use to include
  aggregations variables

- return_cols:

  list: lkup\$return_cols\$pip_grp object. Controls returned columns

## Value

data.table
