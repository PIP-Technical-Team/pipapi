# Load survey year files and store them in a list

Reads each `.fst` file referenced in `metadata`, deflates welfare by CPI
and PPP, and attaches `file` / `reporting_level` columns ready for
[`process_dt()`](https://pip-technical-team.github.io/pipapi/reference/process_dt.md).

## Usage

``` r
load_data_list(metadata)
```

## Arguments

- metadata:

  data.table returned by
  [`subset_lkup()`](https://pip-technical-team.github.io/pipapi/reference/subset_lkup.md),
  containing at least `path`, `reporting_level`, `ppp`, and `cpi`
  columns.

## Value

A list of `data.table` objects, one per unique file path.
