# Load SPR table from aux data

Returns an empty data.table with the correct schema when no data is
available.

## Usage

``` r
get_spr_table(data_dir, table = c("spr_svy", "spr_lnp"))
```

## Arguments

- data_dir:

  character: Data directory

- table:

  character: one of `"spr_svy"` or `"spr_lnp"`

## Value

data.table
