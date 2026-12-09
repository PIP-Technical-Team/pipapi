# Validate that required fields are present in a lkup list

Checks that all fields required by the named context(s) are present in
`lkup`. Raises a tidy error via
[`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html) on
the first missing field.

## Usage

``` r
validate_lkup(lkup, context = "core")
```

## Arguments

- lkup:

  list: The lookup object to validate.

- context:

  character: One or more context names. Allowed values are `"core"`,
  `"new_pathway"`, `"dist_stats"`, `"censoring"`, `"query"`.

## Value

Invisibly returns `lkup` if valid; aborts otherwise.

## Examples

``` r
if (FALSE) { # \dontrun{
validate_lkup(lkup, "core")
validate_lkup(lkup, c("core", "new_pathway"))
} # }
```
