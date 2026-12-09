# Build dictionary for id/reporting_level encoding

Creates a data.table dictionary for mapping (id, reporting_level) pairs
to integer codes for fast joins and decoding. Used for efficient merging
and decoding in the FGT pipeline.

## Usage

``` r
build_pair_dict(lkup, fill_gaps = TRUE)
```

## Arguments

- lkup:

  Lookup object containing refy_lkup and svy_lkup.

- fill_gaps:

  Logical, TRUE for lineup years, FALSE for survey years.

## Value

data.table with columns id, reporting_level, and code.
