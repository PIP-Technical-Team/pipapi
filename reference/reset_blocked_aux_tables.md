# Reset blocked auxiliary tables to their default values

Removes any runtime override set by
[`blocked_aux_tables()`](https://pip-technical-team.github.io/pipapi/reference/blocked_aux_tables.md),
reverting to `.default_blocked_tables`. Primarily useful in tests or
when reinitialising the API configuration.

## Usage

``` r
reset_blocked_aux_tables()
```

## Value

The default blocked table list, invisibly.

## See also

[`blocked_aux_tables()`](https://pip-technical-team.github.io/pipapi/reference/blocked_aux_tables.md)

Other aux:
[`blocked_aux_tables()`](https://pip-technical-team.github.io/pipapi/reference/blocked_aux_tables.md),
[`get_aux_table()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table.md),
[`get_aux_table_ui()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table_ui.md)

## Examples

``` r
blocked_aux_tables(tables = c("foo"))
reset_blocked_aux_tables()
blocked_aux_tables() # back to .default_blocked_tables
#> [1] "national_poverty_lines"
```
