# Update master file with the contents of the dataframe

Update master file with the contents of the dataframe

## Usage

``` r
update_master_file(
  dat,
  cache_file_path,
  fill_gaps,
  verbose = getOption("pipapi.verbose"),
  decimal = 2
)
```

## Arguments

- dat:

  Dataframe to be appended

- cache_file_path:

  path where cache file is saved

- fill_gaps:

  logical: If set to TRUE, will interpolate / extrapolate values for
  missing years

## Value

a number i.e no. of rows updated
