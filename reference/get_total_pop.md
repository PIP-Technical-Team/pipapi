# Compute total population by survey and reporting level

Sums the weights for each (id, reporting_level) group in the combined
survey data. Used as a denominator for FGT and Watts index calculations.

## Usage

``` r
get_total_pop(LDTg)
```

## Arguments

- LDTg:

  List from format_lfst() with DT and g objects.

## Value

data.table with total population by group (columns: id_rl, W).
