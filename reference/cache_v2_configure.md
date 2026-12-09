# Configure cache v2

Normal API and response-cache access is read-only for intermediate
DuckDB files. Use
[`cache_v2_bootstrap_intermediate()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_bootstrap_intermediate.md)
for the explicit write path.

## Usage

``` r
cache_v2_configure(
  root,
  manifest,
  build,
  planned_keys = character(),
  intermediate_mode = "read_only",
  compute_cache = FALSE,
  required = TRUE,
  runtime_max_size = 1024^3
)
```

## Arguments

- root:

  Response cache root.

- manifest:

  Source manifest returned by `cache_v2_manifest()`.

- build:

  Build fingerprint returned by `cache_v2_build()`.

- planned_keys:

  Complete response keys that must not be evicted.

- intermediate_mode:

  Intermediate DuckDB mode. Defaults to `"read_only"`.

- compute_cache:

  Whether computation results may be stored. Defaults to `FALSE`;
  response artifacts are independent of this setting.

- required:

  Whether cache provenance failures are fatal.

- runtime_max_size:

  Maximum size for non-planned runtime artifacts.

## Value

The active cache v2 configuration, invisibly.
