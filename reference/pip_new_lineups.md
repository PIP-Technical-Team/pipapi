# Compute PIP statistics

Compute the main PIP poverty and inequality statistics.

## Usage

``` r
pip_new_lineups(
  country = "ALL",
  year = "ALL",
  povline = 1.9,
  popshare = NULL,
  fill_gaps = FALSE,
  welfare_type = c("all", "consumption", "income"),
  reporting_level = c("all", "national", "rural", "urban"),
  ppp = NULL,
  lkup,
  censor = TRUE,
  lkup_hash = lkup$cache_data_id$hash_pip,
  additional_ind = FALSE
)
```

## Arguments

- country:

  character: Country ISO 3 codes

- year:

  integer: Reporting year

- povline:

  numeric: Poverty line

- popshare:

  numeric: Proportion of the population living below the poverty line

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

- welfare_type:

  character: Welfare type

- reporting_level:

  character: Geographical reporting level

- ppp:

  numeric: Custom Purchase Power Parity value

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

## Examples

``` r
if (FALSE) { # \dontrun{
# Create lkups
lkups <- create_lkups("<data-folder>")

# A single country and year
pip_new_lineups(country = "AGO",
    year = 2000,
    povline = 1.9,
    lkup = lkups)

# All years for a single country
pip_new_lineups(country = "AGO",
    year = "all",
    povline = 1.9,
    lkup = lkups)

# Fill gaps
pip_new_lineups(country = "AGO",
    year = "all",
    povline = 1.9,
    fill_gaps = TRUE,
    lkup = lkups)

} # }
```
