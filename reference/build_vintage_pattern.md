# Build regular expression matching exact vintage folder names

Takes a character vector of vintage folder names and constructs an
anchored regular expression pattern that matches only those exact names.

## Usage

``` r
build_vintage_pattern(folders)
```

## Arguments

- folders:

  character: Vector of vintage folder names

## Value

character scalar regex matching any of the specified folders exactly

## Examples

``` r
build_vintage_pattern(c("20250930_2021_01_02_PROD", "20260922_2021_01_02_PROD"))
#> [1] "^(20250930_2021_01_02_PROD|20260922_2021_01_02_PROD)$"
```
