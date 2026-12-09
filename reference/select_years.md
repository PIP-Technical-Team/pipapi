# Select year rows from a lookup table

Helper function for
[`subset_lkup()`](https://pip-technical-team.github.io/pipapi/reference/subset_lkup.md).

## Usage

``` r
select_years(lkup, keep, year, country, data_dir, valid_regions = NULL)
```

## Arguments

- lkup:

  list: A list of lkup tables

- keep:

  logical vector: current row selection mask

- year:

  integer: Reporting year

- country:

  character: Country ISO 3 codes

- data_dir:

  character: directory path from lkup\$data_root

- valid_regions:

  character: List of valid region codes that can be used for region
  selection

## Value

logical vector
