# Validate and normalise a group_by argument

Checks that the supplied `group_by` value is a single string that exists
in `lkup$query_controls$group_by$values`. Returns a canonical form
suitable for downstream code.

## Usage

``` r
.check_group_by(group_by, lkup)
```

## Arguments

- lkup:

  list: A list of lkup tables

## Value

A single character string (validated grouping key).
