# Frontend Version IDs

Extracts the latest data release date and its available PPP years from
raw version identifiers. The result is suitable for direct JSON
serialization by frontend endpoints.

## Usage

``` r
ui_version_id(versions)
```

## Arguments

- versions:

  Character vector of raw version identifiers in the form
  `yyyymmdd_uuuu` followed by optional metadata.

## Value

A named list whose keys are `ppp_uuuu` and values are normalized
`yyyymmdd_uuuu` version identifiers.
