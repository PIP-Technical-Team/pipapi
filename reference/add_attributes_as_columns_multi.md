# Add attributes as columns for multi-segment reporting levels

Converts attributes on a survey `data.table` (e.g.,
`reporting_level_rows`, `country_code`, `reporting_year`, and
`dist_stats`) into columns, handling **multiple alternating segments**
(e.g., CHN rural/urban/rural/urban) or single-segment cases (e.g., ZAF).

## Usage

``` r
add_attributes_as_columns_multi(dt)
```

## Arguments

- dt:

  A `data.table` with attributes:

  - `reporting_level_rows`: list with `reporting_level` (character) and
    `rows` (integer cumulative row ends).

  - `country_code` (character).

  - `reporting_year` (integer/numeric).

  - `dist_stats` (list) optionally containing `mean` and/or `median`,
    each as a named list/vector keyed by reporting level, or a single
    scalar.

## Value

The same `data.table`, modified by reference, with new columns:
`reporting_level`, `country_code`, `reporting_year`, `file`, and
optionally `mean`, `median`.

## Examples

``` r
# chn2000_cols <- add_attributes_as_columns_multi(chn2000)
# zaf2000_cols <- add_attributes_as_columns_multi(zaf2000)
```
