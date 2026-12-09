# Merge mean and median from dist_stats into an FGT table

Early-returns if the lookup is not on the new lineup version.

## Usage

``` r
get_mean_median(fgt, lkup, fill_gaps)
```

## Arguments

- fgt:

  data.table with FGT measures

- lkup:

  lkup list

- fill_gaps:

  logical: whether lineup-year estimates are being used

## Value

data.table with FGT, mean and median
