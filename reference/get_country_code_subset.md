# Subset country_code values based on matches in \*\_code columns and country_code

This function searches all columns in a data.table ending with '\_code'
(except 'country_code'), as well as 'country_code' itself, and returns a
unique character vector of 'country_code' values for rows where any of
those columns match a value in the provided 'country' vector. If any
value in 'country' is not found in any \*\_code column or in
'country_code', an error is thrown. The input data.table 'dt' should be
'lkup\$aux_files\$country_list', which contains country and region codes
for subsetting.

## Usage

``` r
get_country_code_subset(dt, country)
```

## Arguments

- dt:

  A data.table, typically lkup\$aux_files\$country_list, containing
  country_code and other \*\_code columns.

- country:

  Character vector of country or region codes to match against \*\_code
  columns and country_code.

## Value

A unique character vector of country_code values corresponding to
matches in any \*\_code column or country_code.

## Examples

``` r
if (FALSE) { # \dontrun{
dt <- lkup$aux_files$country_list
get_country_code_subset(dt, c("USA", "EAP"))
} # }
```
