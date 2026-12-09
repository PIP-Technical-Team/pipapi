# Apply censor table to a data.table

Removes rows flagged with `statistic == "all"` and sets individual
statistic columns to `NA` for partial censors.

## Usage

``` r
censor_stats(df, censored_table)
```

## Arguments

- df:

  data.table: Table to censor (must have a `tmp_id` column).

- censored_table:

  data.table: Censor table with columns `id` and `statistic`.

## Value

data.table
