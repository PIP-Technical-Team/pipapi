# Logic for computing new aggregate

Logic for computing new aggregate

Old way to estimate aggregate data

New way to estimate Aggregate data

## Usage

``` r
pip_agg(
  country = "ALL",
  year = "ALL",
  povline = 1.9,
  group_by = "wb",
  welfare_type = c("all", "consumption", "income"),
  reporting_level = c("all", "national"),
  lkup,
  censor = FALSE,
  lkup_hash = lkup$cache_data_id$hash_pip_grp,
  additional_ind = FALSE
)

pip_grp_logic(
  country = "ALL",
  year = "ALL",
  povline = 1.9,
  group_by = "wb",
  welfare_type = c("all", "consumption", "income"),
  reporting_level = c("all", "national"),
  lkup,
  censor = TRUE,
  lkup_hash = lkup$cache_data_id$hash_pip_grp,
  additional_ind = FALSE
)

pip_grp_new(
  country = "ALL",
  year = "ALL",
  povline = 1.9,
  welfare_type = c("all", "consumption", "income"),
  reporting_level = c("all", "national"),
  group_by = "wb",
  lkup,
  censor = TRUE,
  additional_ind = FALSE,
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

- welfare_type:

  character: Welfare type

- reporting_level:

  character: Geographical reporting level

- lkup:

  list: A list of lkup tables

- censor:

  logical: Triggers censoring of country/year statistics

- lkup_hash:

  character: hash of pip

- additional_ind:

  logical: If TRUE add new set of indicators. Default if FALSE

## Value

data.table

data.table

## Examples

``` r
if (FALSE) { # \dontrun{
# Create lkups
} # }
```
