# Read and validate a cache-v2 builder configuration from disk

The builder writes `v2/cache-config.qs` together with its manifest. This
helper validates that configuration against the installed build and the
local source tree, then configures normal read-only access. Missing
canonical DuckDB files are warnings, not configuration failures.

## Usage

``` r
cache_v2_configure_from_disk(
  cache_root,
  data_root,
  config_path = NULL,
  intermediate_mode = "read_only",
  compute_cache = FALSE,
  required = TRUE,
  runtime_max_size = 1024^3
)
```

## Arguments

- cache_root:

  Response cache root.

- data_root:

  Parent data root containing the selected full versions.

- config_path:

  Optional path to `cache-config.qs`.

- intermediate_mode:

  Required intermediate mode. Production mode is `"read_only"`.

- compute_cache:

  Whether computation artifacts may be written.

- required:

  Whether cache provenance failures are fatal.

- runtime_max_size:

  Maximum size for non-planned runtime artifacts.

## Value

The active cache v2 configuration, invisibly.
