# Compute FGT and Watts indices for all groups and poverty lines

Calculates headcount, poverty gap, poverty severity, and Watts index for
each group and poverty line using cumulative sums.

## Usage

``` r
fgt_cumsum(LDTg, tpop, povline, drop_vars = TRUE)
```

## Arguments

- LDTg:

  List from format_lfst() with DT and g objects.

- tpop:

  data.table with total population by group (from get_total_pop()).

- povline:

  Numeric vector of poverty lines.

- drop_vars:

  Logical, if TRUE returns only summary columns.

## Value

data.table with FGT and Watts measures by group and poverty line.
