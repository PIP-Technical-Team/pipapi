# Plan a validated priority response

Uses the same query parsing, defaults, and value checks as the HTTP
filters. The caller must supply an immutable full version and its
attached lookup. This plans query-bearing requests; bare HTTP requests
retain their own defaults.

## Usage

``` r
cache_v2_priority_request(endpoint, params, lkup)
```

## Arguments

- endpoint:

  Priority endpoint slug or path.

- params:

  Named list of typed query parameters, including full version.

- lkup:

  Version lookup attached with cache_v2_attach().

## Value

A response identity, effective URL parameters, UI arguments, and jobs.
