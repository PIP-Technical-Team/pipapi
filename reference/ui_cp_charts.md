# Country Profiles Charts

Provides numbers that will populate the country profile charts.

## Usage

``` r
ui_cp_charts(
  country = "AGO",
  povline = 1.9,
  pop_units = 1e+06,
  lkup,
  lkup_hash = lkup$cache_data_id$hash_ui_cp
)
```

## Arguments

- country:

  character: Country ISO 3 codes

- povline:

  numeric: Poverty line

- pop_units:

  numeric: Units used to express population numbers (default to million)

- lkup:

  list: A list of lkup tables

- lkup_hash:

  character: hash of pip

## Value

list
