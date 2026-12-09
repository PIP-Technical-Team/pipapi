# Create one list of lookups per data version

Create one list of lookups per data version

## Usage

``` r
create_versioned_lkups(
  data_dir,
  vintage_pattern = NULL,
  vintage_folders = NULL,
  schema = NULL
)
```

## Arguments

- data_dir:

  character: Path to the main data directory

- vintage_pattern:

  character: regex that identifies the name pattern of vintage folders,
  or output of
  [`build_vintage_pattern()`](https://pip-technical-team.github.io/pipapi/reference/build_vintage_pattern.md)

- vintage_folders:

  character: Optional character vector of explicit vintage folder names
  to load. When supplied, discovery is restricted strictly to these
  folders.

- schema:

  character: Optional schema identifier (e.g. "new-lineup" or
  "pre-lineup"). When supplied, overrides the date heuristic check and
  sets lineup behavior explicitly.

## Value

A named `list` containing `versions` (character vector of loaded vintage
names), `versions_paths` (named list of lookup objects per vintage), and
`latest_release` (character scalar of the primary release).

## Examples

``` r
if (FALSE) { # \dontrun{
vintages <- read_pairing_vintages(
  pairing_path = "/Data/pairing.yml",
  schema = "new-lineup",
  pipapi_version = "1.5.15"
)
lkups <- create_versioned_lkups(
  data_dir = "/Data",
  vintage_pattern = build_vintage_pattern(vintages),
  schema = "new-lineup"
)
} # }
```
