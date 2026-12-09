# Compute survey year stats

Compute the main PIP poverty and inequality statistics for survey years.

Compute the main PIP poverty and inequality statistics for survey years.

## Usage

``` r
rg_pip_old(
  country,
  year,
  povline,
  popshare,
  welfare_type,
  reporting_level,
  ppp,
  lkup
)

rg_pip_old(
  country,
  year,
  povline,
  popshare,
  welfare_type,
  reporting_level,
  ppp,
  lkup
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

data.frame
