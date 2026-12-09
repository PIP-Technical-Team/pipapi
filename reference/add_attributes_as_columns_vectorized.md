# Add attributes as columns (vectorized, in-place)

Converts survey attributes on a `data.table`—including
`reporting_level_rows`, `country_code`, `reporting_year`, and
`dist_stats`— into columns using a **loop-free, segment-replication**
strategy. Designed for very large tables and objects loaded via
[`readRDS()`](https://rdrr.io/r/base/readRDS.html)/[`load()`](https://rdrr.io/r/base/load.html):
uses `setDT()` and `alloc.col()` to ensure in-place assignment.

## Usage

``` r
add_attributes_as_columns_vectorized(dt)
```

## Arguments

- dt:

  A `data.table` carrying the attributes described above.

## Value

The same `data.table`, modified by reference, with added columns:
`reporting_level`, `country_code`, `reporting_year`, `file`, and (if
present) `mean`, `median`.

## Details

The function expects an attribute `reporting_level_rows`, a list with:

- `reporting_level`: character vector of the level label for each
  segment (e.g., `c("rural","urban","rural", ...)`).

- `rows`: integer vector of **cumulative** row-ends (e.g.,
  `c(100000, 200000, 300000, ...)`).

Segment lengths are computed as `diff(c(0L, rows))`, and
`reporting_level` is replicated with `rep.int(lev, counts)`. Constants
`country_code`, `reporting_year`, and `file`
(`paste0(country_code, "_", reporting_year)`) are added to all rows. If
`dist_stats$mean` / `dist_stats$median` are provided (as named
vectors/lists keyed by level), they are mapped by level name and
replicated per segment. If a level is missing from the names, `NA`
values may result for that segment.

This implementation avoids loops and
[`findInterval()`](https://rdrr.io/r/base/findInterval.html) edge cases,
and modifies `dt` by reference.

## Note

For objects loaded from disk (e.g., via
[`readRDS()`](https://rdrr.io/r/base/readRDS.html)), `alloc.col(dt)`
ensures there is spare column capacity for by-reference assignment.

## Assumptions

- `length(reporting_level_rows$reporting_level) == length(reporting_level_rows$rows)`.

- `rows` are cumulative and non-decreasing, and their segment lengths
  sum to `nrow(dt)`.

- If `dist_stats$mean` / `dist_stats$median` have multiple values, their
  names align with the level labels.

## See also

[`add_attributes_as_columns_multi()`](https://pip-technical-team.github.io/pipapi/reference/add_attributes_as_columns_multi.md),
[`assign_stat()`](https://pip-technical-team.github.io/pipapi/reference/assign_stat.md)

## Examples

``` r
if (FALSE) { # \dontrun{
library(data.table)
dt <- data.table(weight = 1:6, welfare = runif(6))
attr(dt, "reporting_level_rows") <- list(
  reporting_level = c("rural","urban","rural"),
  rows = c(2L, 4L, 6L)
)
attr(dt, "country_code")   <- "XXY"
attr(dt, "reporting_year") <- 2000L
attr(dt, "dist_stats") <- list(
  mean   = list(rural = 2.5, urban = 5.0),
  median = list(rural = 2.0, urban = 4.5)
)

add_attributes_as_columns_vectorized(dt)
head(dt)
} # }
```
