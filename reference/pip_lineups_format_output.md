# Format and finalise pip lineups output

Shared post-processing tail used by both
[`pip_new_lineups()`](https://pip-technical-team.github.io/pipapi/reference/pip_new_lineups.md)
and
[`pip_old_lineups()`](https://pip-technical-team.github.io/pipapi/reference/pip_old_lineups.md).
Responsibilities (in order):

1.  Attach pre-computed distributional statistics.

2.  Attach aggregate medians.

3.  Zero out distributional vars and set `estimate_type` for lineup
    years.

4.  Filter to the requested `reporting_level`.

5.  Censor country rows when `censor = TRUE`.

6.  Optionally add additional indicators.

7.  Keep only the relevant output columns.

8.  Round all doubles to 12 significant digits.

9.  Sort by `country_code`, `reporting_year`, `reporting_level`,
    `welfare_type`.

10. Remove duplicates with
    [`collapse::funique()`](https://fastverse.org/collapse/reference/funique.html).

## Usage

``` r
pip_lineups_format_output(
  out,
  lkup,
  fill_gaps,
  reporting_level,
  censor,
  additional_ind,
  use_old_dist_stats = FALSE
)
```

## Arguments

- out:

  data.table: main output data passed in from the caller

- lkup:

  list: a versioned lkup list (same object as in callers)

- fill_gaps:

  logical: forwarded from the caller

- reporting_level:

  character: forwarded from the caller

- censor:

  logical: forwarded from the caller

- additional_ind:

  logical: forwarded from the caller

- use_old_dist_stats:

  logical: if `TRUE` use
  [`add_dist_stats_old()`](https://pip-technical-team.github.io/pipapi/reference/add_dist_stats_old.md)
  (frozen old pathway); if `FALSE` (default) use
  [`add_dist_stats()`](https://pip-technical-team.github.io/pipapi/reference/add_dist_stats.md)
  (new pathway). Default is `FALSE`.

## Value

data.table with final output columns, ordered and de-duplicated
