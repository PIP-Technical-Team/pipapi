# Subset look-up data

Subset look-up data

## Usage

``` r
subset_lkup(
  country,
  year,
  welfare_type,
  reporting_level,
  lkup,
  valid_regions,
  data_dir = NULL,
  povline,
  cache_file_path,
  fill_gaps,
  popshare = NULL
)
```

## Arguments

- country:

  character: Country ISO 3 codes

- year:

  integer: Reporting year

- welfare_type:

  character: Welfare type

- reporting_level:

  character: Geographical reporting level

- lkup:

  list: A list of lkup tables

- valid_regions:

  character: List of valid region codes that can be used for region
  selection

- data_dir:

  character: directory path from lkup\$data_root

- povline:

  numeric: Poverty line

- cache_file_path:

  file path for cache

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

- popshare:

  numeric: Proportion of the population living below the poverty line

## Value

data.frame
