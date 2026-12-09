# Helper function to retrieve variables needed to handle imputation of missing data

Helper function to retrieve variables needed to handle imputation of
missing data

## Usage

``` r
get_md_vars(md, ctr_alt_agg, year, off_alt_agg, user_off_reg)
```

## Arguments

- md:

  data.frame: Table of country/year with missing data

- ctr_alt_agg:

  character: Countries in alternative aggregate

- year:

  character: Years

- off_alt_agg:

  character: Instruction about how to handle official and alternate
  aggregates

- user_off_reg:

  character: Official regions requested by user

## Value

list
