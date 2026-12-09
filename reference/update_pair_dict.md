# Update dictionary with new (id, reporting_level) pairs

Appends new (id, reporting_level) pairs to the dictionary if needed,
ensuring all groups are encoded. Used to keep the dictionary in sync
with new survey data.

## Usage

``` r
update_pair_dict(dict, DT, id_col = "id", level_col = "reporting_level")
```

## Arguments

- dict:

  data.table dictionary from build_pair_dict().

- DT:

  data.table with id and reporting_level columns.

- id_col:

  Name of id column.

- level_col:

  Name of reporting level column.

## Value

Updated data.table dictionary.
