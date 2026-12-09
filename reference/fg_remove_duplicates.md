# Remove duplicated rows created during the interpolation process

Remove duplicated rows created during the interpolation process

## Usage

``` r
fg_remove_duplicates(
  df,
  cols = c("comparable_spell", "cpi", "display_cp", "gd_type", "path",
    "predicted_mean_ppp", "survey_acronym", "survey_comparability", "survey_coverage",
    "survey_id", "survey_mean_lcu", "survey_mean_ppp", "survey_median_lcu",
    "survey_median_ppp", "survey_time", "survey_year", "surveyid_year"),
  use_new_lineup_version = FALSE
)
```

## Arguments

- df:

  data.table: Table of results created in
  [`fg_pip()`](https://pip-technical-team.github.io/pipapi/reference/fg_pip.md)

- cols:

  character: Columns with potential duplicate values

## Value

data.table
