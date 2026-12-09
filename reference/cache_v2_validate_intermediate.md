# Validate one canonical intermediate database

Validate one canonical intermediate database

## Usage

``` r
cache_v2_validate_intermediate(
  lkup,
  path = NULL,
  require_rows = FALSE,
  poverty_lines = NULL
)
```

## Arguments

- lkup:

  A lookup attached to cache-v2 provenance.

- path:

  Optional canonical database path.

- require_rows:

  Require both result tables to contain rows.

- poverty_lines:

  Optional poverty lines that must exist in both tables.

## Value

A validation report, invisibly.
