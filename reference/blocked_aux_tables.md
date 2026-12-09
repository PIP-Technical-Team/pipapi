# Get or set the list of blocked auxiliary tables

When called with no arguments, returns the currently blocked table
names. When called with `tables`, stores that vector as the new blocked
list for the duration of the R session. Blocked tables are excluded from
[`get_aux_table()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table.md)
and the API listing endpoints, and behave as if they do not exist.

## Usage

``` r
blocked_aux_tables(tables = NULL)
```

## Arguments

- tables:

  `character` vector of auxiliary table names to block, or `NULL`
  (default) to retrieve the current blocked list without modifying it.
  Table names are not validated against the available tables at this
  point — a misspelled name will be silently ignored at query time.

## Value

When getting: a character vector of currently blocked table names. When
setting: the new blocked list, invisibly.

## Details

The default list is defined in `.default_blocked_tables` at the top of
`R/blocked_aux_tables.R`. Edit or empty that constant when a table no
longer needs to be blocked.

## See also

[`reset_blocked_aux_tables()`](https://pip-technical-team.github.io/pipapi/reference/reset_blocked_aux_tables.md),
[`get_aux_table()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table.md),
[`create_lkups()`](https://pip-technical-team.github.io/pipapi/reference/create_lkups.md)

Other aux:
[`get_aux_table()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table.md),
[`get_aux_table_ui()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table_ui.md),
[`reset_blocked_aux_tables()`](https://pip-technical-team.github.io/pipapi/reference/reset_blocked_aux_tables.md)

## Examples

``` r
# Retrieve the current blocked list
blocked_aux_tables()
#> [1] "national_poverty_lines"

# Override at API startup
blocked_aux_tables(tables = c("national_poverty_lines"))

# Reset to defaults
reset_blocked_aux_tables()
```
