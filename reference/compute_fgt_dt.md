# Efficient FGT calculation for a data.table and vector of poverty lines

Efficient FGT calculation for a data.table and vector of poverty lines

## Usage

``` r
compute_fgt_dt(dt, welfare, weight, povlines, mean_and_med = FALSE)
```

## Arguments

- dt:

  data frame with `welfare` and `weight` columns

- welfare:

  character: welfare variable name

- weight:

  character: weight variable name

- povlines:

  double: vector with poveryt lines

## Value

data.table with estimates poverty estimates
