# Compute various aggregations of PIP statistics

Compute various aggregations of PIP statistics

## Usage

``` r
pip_grp(
  country = "ALL",
  year = "ALL",
  povline = 1.9,
  group_by = "wb",
  welfare_type = c("all", "consumption", "income"),
  reporting_level = c("all", "national"),
  lkup,
  censor = TRUE,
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

## Value

data.table

## Examples

``` r
if (FALSE) { # \dontrun{
# Create lkups
lkups <- create_lkups("<data-folder>")

# A single country and year
pip_grp(country = "all",
        year = 2000,
        povline = 1.9,
        group_by = "wb",
        lkup = lkups)
} # }
```
