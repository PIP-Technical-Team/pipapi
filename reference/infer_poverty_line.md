# Infer the poverty line for a given population share

Computes the welfare value (poverty line) corresponding to a given
population share, using either nearest or interpolated weighted quantile
methods. Supports both discrete (nearest) and linear interpolation
approaches, and can optionally average neighbors for ties.

## Usage

``` r
infer_poverty_line(
  welfare,
  weight,
  popshare = 0.5,
  include = FALSE,
  method = c("nearest", "interp"),
  assume_sorted = TRUE
)
```

## Arguments

- welfare:

  Numeric vector of welfare values (e.g., income or consumption).

- weight:

  Numeric vector of sampling weights (must be non-negative, same length
  as welfare).

- popshare:

  Numeric vector of population shares (probabilities in \[0, 1\]);
  default is 0.5 (median).

- include:

  Logical; if TRUE, averages neighbors for ties (only for method =
  "nearest").

- method:

  Character; either "nearest" (default, discrete quantile) or "interp"
  (weighted linear interpolation).

- assume_sorted:

  Logical; if TRUE, assumes welfare and weight are already sorted by
  welfare.

## Value

Numeric vector of poverty line(s) corresponding to the requested
population share(s).

## Details

- If method = "nearest", returns the welfare value at the closest
  cumulative weight fraction to each popshare.

- If method = "interp", uses collapse::fquantile for weighted linear
  interpolation.

- If include = TRUE (and method = "nearest"), averages the two closest
  neighbors using their weights.

- Returns numeric(0) if popshare is empty.
