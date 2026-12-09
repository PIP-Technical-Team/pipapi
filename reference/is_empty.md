# Test whether a vector is length zero and is not NULL

Test whether a vector is length zero and is not NULL

## Usage

``` r
is_empty(x)
```

## Arguments

- x:

  Vector to test

## Value

logical. `TRUE` if `x` is empty but not `NULL`

## Examples

``` r
x <- vector()
is_empty(x)
#> [1] TRUE

y <- NULL
length(y)
#> [1] 0
is_empty(y)
#> [1] FALSE
```
