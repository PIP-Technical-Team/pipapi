# Populate a list from same-named objects in the parent frame

Fills named elements of `l` with the values of identically-named objects
found in the calling function's environment.

## Usage

``` r
fillin_list(l, assign = TRUE)
```

## Arguments

- l:

  list to populate. All names must exist in the parent frame.

- assign:

  logical: whether to assign the filled list back to the parent frame
  variable of the same name.

## Value

The populated list `l` (invisibly).

## Examples

``` r
l <- list(x = NULL,
y = NULL,
z = NULL)

x <-  2
y <-  "f"
z <- TRUE
fillin_list(l)
l
#> $x
#> [1] 2
#> 
#> $y
#> [1] "f"
#> 
#> $z
#> [1] TRUE
#> 
```
