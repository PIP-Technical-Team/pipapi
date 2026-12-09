# Should the new lineup approach be used?

Check if the date in a string is more recent than May 2025.

## Usage

``` r
use_new_lineup_version(x)
```

## Arguments

- x:

  A character vector where each element starts with an 8-digit date in
  the format `YYYYMMDD`.

## Value

A logical vector: `TRUE` if the extracted date is after May 1st, 2025,
otherwise `FALSE`.

## Details

Note: In the code-data pairing architecture, container startup loading
in
[`create_versioned_lkups()`](https://pip-technical-team.github.io/pipapi/reference/create_versioned_lkups.md)
passes explicit `schema` configuration rather than relying on this date
heuristic. This function is maintained for backward compatibility and
internal fallback.

This function extracts the first 8 characters from an input string,
interprets them as a date in the format `YYYYMMDD`, and checks whether
this date is more recent than May 1st, 2025.

## Examples

``` r
use_new_lineup_version("20250401_2021_01_02_PROD") # FALSE
#> [1] FALSE
use_new_lineup_version("20250615_2021_01_02_PROD") # TRUE
#> [1] TRUE
```
