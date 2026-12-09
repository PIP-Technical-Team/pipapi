# Plan prerequisites even when a priority response already exists

In particular, a surviving Country Profiles response or outer
computation does not establish that the shared all-country pip result
still exists.

## Usage

``` r
cache_v2_priority_dependencies(request, lkup)
```

## Arguments

- request:

  A request returned by cache_v2_priority_request().

- lkup:

  The full version lookup used to plan the request.

## Value

A list of jobs with identity, operation, args, and lookup_variant.
