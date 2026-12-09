# Country Profiles Key Indicators

Provides numbers that will population for country profiles key
indicators.

## Usage

``` r
ui_cp_key_indicators(
  country = "AGO",
  povline = NULL,
  lkup,
  lkup_hash = lkup$cache_data_id$hash_ui_cp
)
```

## Arguments

- country:

  character: Country ISO 3 codes

- povline:

  numeric: Poverty line

- lkup:

  list: A list of lkup tables

- lkup_hash:

  character: hash of pip

## Value

list
