# Select country rows from a lookup table

Helper function for
[`subset_lkup()`](https://pip-technical-team.github.io/pipapi/reference/subset_lkup.md).

## Usage

``` r
select_country(lkup, keep, country, valid_regions)
```

## Arguments

- lkup:

  list: A list of lkup tables

- keep:

  logical vector: current row selection mask

- country:

  character: Country ISO 3 codes

- valid_regions:

  character: List of valid region codes that can be used for region
  selection

## Value

logical vector
