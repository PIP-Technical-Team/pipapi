# Efficient unnest_longer for data.tables

An efficient alternative to `tidyr::unnest_longer()` that operates
directly on data.tables.

## Usage

``` r
unnest_dt_longer(tbl, cols)
```

## Arguments

- tbl:

  a dataframe/tibble/data.table

- cols:

  one or more column names in `tbl` that contain list columns

## Value

A longer data.table

## Examples

``` r
if (FALSE) { # \dontrun{
df <- data.frame(
 a = LETTERS[1:5],
 b = LETTERS[6:10],
 list_column1 = list(c(LETTERS[1:5]), "F", "G", "H", "I"),
 list_column2 = list(c(LETTERS[1:5]), "F", "G", "H", "K")
)
 unnest_dt_longer(df, grep("^list_column", names(df), value = TRUE))
} # }
```
