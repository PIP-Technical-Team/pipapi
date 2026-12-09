# Filter a survey lookup table by country, year, welfare type, and reporting level

Filter a survey lookup table by country, year, welfare type, and
reporting level

## Usage

``` r
lkup_filter(
  lkup,
  country,
  year,
  valid_regions,
  reporting_level,
  welfare_type,
  data_dir
)
```

## Arguments

- lkup:

  data.table: The survey lookup table (typically `lkup$svy_lkup`).

- country:

  character: Country ISO3 codes or "ALL"

- year:

  integer or character: Reporting year(s), "ALL", or "MRV"

- valid_regions:

  character: Valid region codes from `lkup$query_controls`

- reporting_level:

  character: Requested reporting level

- welfare_type:

  character: Requested welfare type

- data_dir:

  character: Path to main data directory (`lkup$data_root`)
