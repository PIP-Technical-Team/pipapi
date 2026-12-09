# Helper function to determine whether an API call is compute intensive and should be forked to a parallel process to avoid blocking the main R process

Helper function to determine whether an API call is compute intensive
and should be forked to a parallel process to avoid blocking the main R
process

## Usage

``` r
is_forked(country, year, intensity_threshold = 40, include_year = TRUE)
```

## Arguments

- country:

  character: selected countries

- year:

  character: selected years

- intensity_threshold:

  numeric: Number of selected country/year above which the request will
  be considered intensive

- include_year:

  logical: Whether year selection should be included to determine the
  intensity of the request

## Value

logical
