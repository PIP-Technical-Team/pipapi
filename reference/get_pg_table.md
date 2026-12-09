# Load Prosperity Gap table from aux data

Returns an empty data.table with the correct schema when no data is
available.

## Usage

``` r
get_pg_table(data_dir, table = c("pg_svy", "pg_lnp"))
```

## Arguments

- data_dir:

  character: Data directory

- table:

  character: one of `"pg_svy"` or `"pg_lnp"`

## Value

data.table
