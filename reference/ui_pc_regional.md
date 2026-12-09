# Poverty Calculator regional aggregates

Provides numbers that will populate poverty calculator regional
aggregates for all years.

## Usage

``` r
ui_pc_regional(
  country = "ALL",
  year = "ALL",
  povline = 1.9,
  pop_units = 1e+06,
  lkup,
  lkup_hash = lkup$cache_data_id$hash_pip_grp
)
```

## Arguments

- country:

  character: Country ISO 3 codes

- year:

  integer: Reporting year

- povline:

  numeric: Poverty line

- pop_units:

  numeric: Units used to express population numbers (default to million)

- lkup:

  list: A list of lkup tables

- lkup_hash:

  character: hash of pip

## Value

data.table
