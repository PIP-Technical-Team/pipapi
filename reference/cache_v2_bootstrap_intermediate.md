# Bootstrap canonical intermediate DuckDB files

This is the only cache-v2 operation that creates or rebuilds canonical
intermediate databases. Normal API and pre-cache requests never call it.

## Usage

``` r
cache_v2_bootstrap_intermediate(
  lkups,
  povlines = NULL,
  recreate = FALSE,
  country = "ALL",
  year = "ALL"
)
```

## Arguments

- lkups:

  Versioned lookups returned by
  [`create_versioned_lkups()`](https://pip-technical-team.github.io/pipapi/reference/create_versioned_lkups.md).

- povlines:

  Optional poverty-line vector. If omitted, use each version's
  `poverty_lines` auxiliary table.

- recreate:

  Rebuild existing files when `TRUE`.

- country:

  Country selection for bootstrap calculations.

- year:

  Year selection for bootstrap calculations.

## Value

A per-version status data frame.
