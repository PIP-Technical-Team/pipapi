# Country Profiles Key Indicators download

Helper function to download Country Profile data

## Usage

``` r
ui_cp_download(
  country = "AGO",
  year = "ALL",
  povline = 1.9,
  lkup,
  lkup_hash = lkup$cache_data_id$hash_ui_cp
)
```

## Arguments

- country:

  character: Country ISO 3 codes

- year:

  integer: Reporting year

- povline:

  numeric: Poverty line

- lkup:

  list: A list of lkup tables

- lkup_hash:

  character: hash of pip

## Value

list
