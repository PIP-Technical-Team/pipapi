# Assign a per-level statistic to a data.table column (by reference)

Replicates a statistic per reporting-level segment and assigns it to a
new column in `dt`, **in place**. `stat` can be a scalar (broadcast), a
named vector, or a named list (one value per level).

## Usage

``` r
assign_stat(dt, lev, counts, stat, colname)
```

## Arguments

- dt:

  A `data.table`. Modified by reference.

- lev:

  Character vector of reporting-level labels per segment (e.g.,
  `c("rural","urban","rural", ...)`).

- counts:

  Integer vector of segment lengths matching `lev` (e.g.,
  `c(100000, 100000, 100000, ...)`).

- stat:

  A numeric scalar, named vector, or named list with one value per level
  (names must match `lev` values).

- colname:

  Name of the column to create/overwrite.

## Value

Invisibly returns `dt` (modified by reference).

## Examples

``` r
# assign_stat(dt, lev, counts, list(rural = 2.6, urban = 5.5), "mean")
```
