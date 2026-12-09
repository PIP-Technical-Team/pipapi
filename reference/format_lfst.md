# Format loaded survey list for grouped poverty analysis

Combines a list of survey data.tables into a single data.table and
encodes group identifiers using a dictionary. Returns a data.table and a
GRP object for efficient grouped operations, used as a preprocessing
step for FGT and population calculations.

## Usage

``` r
format_lfst(lfst, dict)
```

## Arguments

- lfst:

  Named list of data.tables, as returned by load_list_refy().

- dict:

  data.table dictionary for id/reporting_level encoding (from
  build_pair_dict()).

## Value

List with elements: DT (data.table of all surveys, with id_rl) and g
(GRP object for grouping by id_rl).
