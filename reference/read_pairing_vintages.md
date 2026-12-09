# Read vintage folder names for a pairing from pairing.yml

Reads a pairing configuration file produced by `{pipschema}` and returns
the list of vintage folder names matching the container's schema and/or
pipapi version / commit SHA.

## Usage

``` r
read_pairing_vintages(
  pairing_path,
  schema = NULL,
  pipapi_version = NULL,
  pipapi_sha = NULL
)
```

## Arguments

- pairing_path:

  character: Path to the pairing.yml file

- schema:

  character: Optional schema name (e.g. "new-lineup" or "pre-lineup")

- pipapi_version:

  character: Optional pipapi version string (e.g. "1.5.15")

- pipapi_sha:

  character: Optional 40-character pipapi commit SHA

## Value

character vector of unique, sorted vintage folder names

## Examples

``` r
if (FALSE) { # \dontrun{
read_pairing_vintages(
  pairing_path = "/Data/pairing.yml",
  schema = "new-lineup",
  pipapi_version = "1.5.15"
)
} # }
```
