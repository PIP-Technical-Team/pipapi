# Poverty Calculator Main chart

Provides numbers that will populate the poverty calculator main chart.

## Usage

``` r
ui_pc_charts(
  country = c("AGO"),
  year = "all",
  povline = 1.9,
  fill_gaps = FALSE,
  group_by = "none",
  welfare_type = c("all", "consumption", "income"),
  reporting_level = c("all", "national", "rural", "urban"),
  pop_units = 1e+06,
  censor = TRUE,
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

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

- welfare_type:

  character: Welfare type

- reporting_level:

  character: Geographical reporting level

- pop_units:

  numeric: Units used to express population numbers (default to million)

- censor:

  logical: Triggers censoring of country/year statistics

- lkup:

  list: A list of lkup tables

- lkup_hash:

  character: hash of pip

## Value

data.table
