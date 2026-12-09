# Create look-up tables

Create look-up tables that can be passed to
[`pip()`](https://pip-technical-team.github.io/pipapi/reference/pip.md).

## Usage

``` r
create_lkups(data_dir, versions, schema = NULL)
```

## Arguments

- data_dir:

  character: Path to PIP data root folder.

- versions:

  character: Available data versions

- schema:

  character: Optional schema identifier (e.g. "new-lineup" or
  "pre-lineup"). When supplied, overrides the date heuristic check and
  sets lineup behavior explicitly.

## Value

list
