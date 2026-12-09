# Decode integer code to (id, reporting_level) labels

Joins a data.table with a dictionary to recover id and reporting_level
columns from integer codes. Used after FGT calculations to restore
human-readable labels.

## Usage

``` r
decode_pairs(
  DT,
  dict,
  code_col = "id_rl",
  id_col = "id",
  level_col = "reporting_level",
  keep_code = FALSE,
  add_true_vars = TRUE,
  verbose = 0L
)
```

## Arguments

- DT:

  data.table to decode.

- dict:

  data.table from build_pair_dict().

- code_col:

  Name of code column in DT.

- id_col:

  Name of id column in dict.

- level_col:

  Name of reporting level column in dict.

- keep_code:

  Logical, keep code column if TRUE.

- add_true_vars:

  Logical, add country_code and reporting_year columns and remove id.

- verbose:

  Integer, verbosity level.

## Value

data.table with id and reporting_level columns added.
