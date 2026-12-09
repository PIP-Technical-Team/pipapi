# Assert that a single field is present in a lkup list

Assert that a single field is present in a lkup list

## Usage

``` r
assert_lkup_field(lkup, field)
```

## Arguments

- lkup:

  list: The lookup object to check.

- field:

  character scalar: The field name to look for.

## Value

Invisibly returns `lkup` if the field exists; aborts otherwise.

## Examples

``` r
if (FALSE) { # \dontrun{
assert_lkup_field(lkup, "svy_lkup")
} # }
```
