# Compute imputed year stats

Compute the main PIP poverty and inequality statistics for imputed
years.

## Usage

``` r
fg_pip(
  country,
  year,
  povline,
  popshare,
  welfare_type,
  reporting_level,
  ppp,
  lkup,
  pipenv = NULL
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

- welfare_type:

  character: Welfare type

- reporting_level:

  character: Geographical reporting level

- ppp:

  numeric: Custom Purchase Power Parity value

- lkup:

  list: A list of lkup tables

## Value

data.frame
