# Get a value from .pipapienv

Get a value from .pipapienv

## Usage

``` r
get_from_pipapienv(key)
```

## Arguments

- key:

  A character string representing the key

## Value

The value associated with the key in .pipapienv

## Examples

``` r
set_in_pipapienv("example_key", 42)
get_from_pipapienv("example_key") # returns 42
#> [1] 42
```
