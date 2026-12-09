# Create countries vectors

This functions selects the correct countries to be used in the
aggregates selected by the user, either official or alternative
aggregates.

## Usage

``` r
create_countries_vctr(country, year, lkup)
```

## Arguments

- country:

  character: Country ISO 3 codes

- year:

  integer: Reporting year

- lkup:

  lkup object

- valid_years:

  list: Valid years information provided through lkup object

## Value

a list of vectors with countries and regions code to be used in
[`pip()`](https://pip-technical-team.github.io/pipapi/reference/pip.md)
and
[`pip_grp()`](https://pip-technical-team.github.io/pipapi/reference/pip_grp.md)
