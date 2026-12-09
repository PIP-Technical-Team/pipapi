# Encode (id, reporting_level) pairs as integer codes

Joins a data.table with a dictionary to add an integer code column for
each (id, reporting_level) pair. Used for efficient grouping and
decoding in the FGT pipeline.

## Usage

``` r
encode_pairs(
  DT,
  dict,
  id_col = "id",
  level_col = "reporting_level",
  code_col = "id_rl",
  drop_labels = FALSE,
  strict = TRUE,
  verbose = 0L
)
```

## Arguments

- DT:

  data.table to encode.

- dict:

  data.table from build_pair_dict().

- id_col:

  Name of id column.

- level_col:

  Name of reporting level column.

- code_col:

  Name of code column to write.

- drop_labels:

  Logical, drop id and level columns if TRUE.

- strict:

  Logical, error if any pairs are missing from dict.

- verbose:

  Integer, verbosity level.

## Value

data.table with code column added.
