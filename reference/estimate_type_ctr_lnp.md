# Add estimate_type to country-level lineup estimates

Labels each row as `"actual"` (survey year), `"projection"`
(interpolated), or `"nowcast"` (beyond regional lineup year).

## Usage

``` r
estimate_type_ctr_lnp(out, lkup)
```

## Arguments

- out:

  data.table: current database

- lkup:

  list: lkup list

## Value

data.table with `estimate_type` column added
