# Normalize API query arguments for caching

Ensures that:

- All keys are sorted alphabetically (so order of args never matters)

- NULL or empty arguments are dropped

- Numeric poverty lines are rounded consistently

- Logical arguments are coerced to TRUE/FALSE

- Character vectors are deduplicated and sorted (case preserved)

- Nested lists are normalized recursively

## Usage

``` r
normalize_args(params, round_digits = 2L, skip = c("lkup"))
```

## Arguments

- params:

  List of query parameters (typically req\$argsQuery)

- round_digits:

  Integer, how many digits to round numeric poverty lines

- skip:

  character vector of arguments to exclude

## Value

A cleaned and normalized list, safe for memoise/cache keys
