# Add all variables estimated outside the core pipeline

Orchestrates the addition of SPL/SPR, Prosperity Gap, and distribution
type. Any future out-of-pipeline variables should be added here.

## Usage

``` r
add_vars_out_of_pipeline(out, fill_gaps, lkup)
```

## Arguments

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

- lkup:

  list: lookup table

## Value

data.table (modified in-place)
