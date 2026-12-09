# Return the rows of the table if they exist in master file

Return the rows of the table if they exist in master file

## Usage

``` r
return_if_exists(
  slkup,
  povline,
  cache_file_path,
  fill_gaps,
  verbose = getOption("pipapi.verbose")
)
```

## Arguments

- povline:

  numeric: Poverty line

- cache_file_path:

  file path for cache

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

## Value

list with 3 elements data_present_in_master, modified `lkup` value and
`povline`
