# Read survey microdata

Reads welfare and weight columns from one or more fst files. For
urban/rural reporting levels the `area` column is used to subset rows.

## Usage

``` r
get_svy_data(svy_id, reporting_level, path)
```

## Arguments

- svy_id:

  character: Survey ID (used only for naming output list elements)

- reporting_level:

  character: Geographical reporting level

- path:

  character: Path(s) to survey fst files

## Value

Named list of data.tables, one per element of `path`
