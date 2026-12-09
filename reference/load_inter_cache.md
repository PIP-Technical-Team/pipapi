# Load Intermediate cache data

Load Intermediate cache data

## Usage

``` r
load_inter_cache(
  lkup = NULL,
  cache_file_path = NULL,
  fill_gaps = FALSE,
  poverty_lines = NULL
)
```

## Arguments

- cache_file_path:

  file path for cache

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

- poverty_lines:

  Optional poverty lines to read. `NULL` reads all rows.

## Value

cached data frame
