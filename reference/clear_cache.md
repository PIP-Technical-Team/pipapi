# Clear a cachem disk cache

Resets the cache and reports success or failure.

## Usage

``` r
clear_cache(cd)
```

## Arguments

- cd:

  A
  [`cachem::cache_disk()`](https://cachem.r-lib.org/reference/cache_disk.html)
  object

## Value

Named list with `$status` (`"success"` or `"error"`) and `$msg`.
