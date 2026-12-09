# Label regional estimates by estimate type

Classifies regional estimates as `"actual"`, `"projection"`, or
`"nowcast"` and censors specific stats where applicable.

## Usage

``` r
estimate_type_var(df, lkup)
```

## Arguments

- df:

  data.table: Table to process.

- lkup:

  list: lkup value
