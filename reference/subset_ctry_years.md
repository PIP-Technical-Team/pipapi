# Subset country-years interpolation table

Filters the country-years table (part of the interpolated_list object)
created at start time to facilitate imputations.

## Usage

``` r
subset_ctry_years(country, year, lkup, valid_regions, data_dir)
```

## Arguments

- country:

  character: Country ISO 3 codes

- year:

  integer: Reporting year

- lkup:

  list: A list of lkup tables

- valid_regions:

  character: List of valid region codes

- data_dir:

  character: directory path from lkup\$data_root

## Value

data.frame
