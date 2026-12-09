# Package index

## Poverty and distribution estimates

- [`fg_assign_nas_values_to_dup_cols_old()`](https://pip-technical-team.github.io/pipapi/reference/fg_assign_nas_values_to_dup_cols_old.md)
  : OLD: Coerce variable causing potential duplicates to NAs
- [`fg_remove_duplicates_old()`](https://pip-technical-team.github.io/pipapi/reference/fg_remove_duplicates_old.md)
  : OLD: Remove duplicated rows created during the interpolation process
- [`fg_standardize_cache_id_old()`](https://pip-technical-team.github.io/pipapi/reference/fg_standardize_cache_id_old.md)
  : OLD: Standardize cache_id format to avoid duplication of rows
- [`pip()`](https://pip-technical-team.github.io/pipapi/reference/pip.md)
  : Compute PIP statistics
- [`pip_aggregate()`](https://pip-technical-team.github.io/pipapi/reference/pip_aggregate.md)
  : Calculate estimates for aggregates different to the official
  regional aggregation
- [`pip_grp()`](https://pip-technical-team.github.io/pipapi/reference/pip_grp.md)
  : Compute various aggregations of PIP statistics
- [`pip_new_lineups()`](https://pip-technical-team.github.io/pipapi/reference/pip_new_lineups.md)
  : Compute PIP statistics
- [`pip_old()`](https://pip-technical-team.github.io/pipapi/reference/pip_old.md)
  : Compute PIP statistics
- [`pip_old_lineups()`](https://pip-technical-team.github.io/pipapi/reference/pip_old_lineups.md)
  : Compute PIP statistics - Old lineups function

## Cache and lookup tables

- [`cache_v2_bootstrap_intermediate()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_bootstrap_intermediate.md)
  : Bootstrap canonical intermediate DuckDB files
- [`cache_v2_configure()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_configure.md)
  : Configure cache v2
- [`cache_v2_configure_from_disk()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_configure_from_disk.md)
  : Read and validate a cache-v2 builder configuration from disk
- [`cache_v2_priority_dependencies()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_priority_dependencies.md)
  : Plan prerequisites even when a priority response already exists
- [`cache_v2_priority_request()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_priority_request.md)
  : Plan a validated priority response
- [`cache_v2_release_contract()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_release_contract.md)
  : Create the portable cache release contract
- [`cache_v2_validate_intermediate()`](https://pip-technical-team.github.io/pipapi/reference/cache_v2_validate_intermediate.md)
  : Validate one canonical intermediate database
- [`create_versioned_lkups()`](https://pip-technical-team.github.io/pipapi/reference/create_versioned_lkups.md)
  : Create one list of lookups per data version
- [`lkup`](https://pip-technical-team.github.io/pipapi/reference/lkup.md)
  : List of lookup values
- [`load_inter_cache()`](https://pip-technical-team.github.io/pipapi/reference/load_inter_cache.md)
  : Load Intermediate cache data

## Vintages and pairing

- [`build_vintage_pattern()`](https://pip-technical-team.github.io/pipapi/reference/build_vintage_pattern.md)
  : Build regular expression matching exact vintage folder names

- [`citation_from_version()`](https://pip-technical-team.github.io/pipapi/reference/citation_from_version.md)
  : Return citation from the version

- [`create_vintage_pattern_call()`](https://pip-technical-team.github.io/pipapi/reference/create_vintage_pattern_call.md)
  :

  create vintage call to be parsed into `get_vintage_pattern_regex()`

- [`get_pip_version()`](https://pip-technical-team.github.io/pipapi/reference/get_pip_version.md)
  : Return the versions of the pip packages used for computations

- [`read_pairing_vintages()`](https://pip-technical-team.github.io/pipapi/reference/read_pairing_vintages.md)
  : Read vintage folder names for a pairing from pairing.yml

- [`return_correct_version()`](https://pip-technical-team.github.io/pipapi/reference/return_correct_version.md)
  : Return the version of the data

- [`ui_version_id()`](https://pip-technical-team.github.io/pipapi/reference/ui_version_id.md)
  : Frontend Version IDs

- [`use_new_lineup_version()`](https://pip-technical-team.github.io/pipapi/reference/use_new_lineup_version.md)
  : Should the new lineup approach be used?

- [`version_dataframe()`](https://pip-technical-team.github.io/pipapi/reference/version_dataframe.md)
  : Return versions of the data available.

## Endpoints and parameters

- [`get_param_values()`](https://pip-technical-team.github.io/pipapi/reference/get_param_values.md)
  : Get valid query parameter values Get vector of accepted query
  parameter values for the API
- [`resolve_openapi_parameter_refs()`](https://pip-technical-team.github.io/pipapi/reference/resolve_openapi_parameter_refs.md)
  : Inline reusable OpenAPI parameter references
- [`safe_endpoint()`](https://pip-technical-team.github.io/pipapi/reference/safe_endpoint.md)
  : Wrap a Plumber endpoint with standardized error handling

## Other functions and data

- [`add_attributes_as_columns_multi()`](https://pip-technical-team.github.io/pipapi/reference/add_attributes_as_columns_multi.md)
  : Add attributes as columns for multi-segment reporting levels

- [`add_attributes_as_columns_vectorized()`](https://pip-technical-team.github.io/pipapi/reference/add_attributes_as_columns_vectorized.md)
  : Add attributes as columns (vectorized, in-place)

- [`add_dist_stats()`](https://pip-technical-team.github.io/pipapi/reference/add_dist_stats.md)
  : Add pre-computed distributional stats (new pathway)

- [`add_dist_stats_old()`](https://pip-technical-team.github.io/pipapi/reference/add_dist_stats_old.md)
  : Add pre-computed distributional stats (old pathway)

- [`assign_serializer()`](https://pip-technical-team.github.io/pipapi/reference/assign_serializer.md)
  : Helper function to return correct serializer

- [`assign_stat()`](https://pip-technical-team.github.io/pipapi/reference/assign_stat.md)
  : Assign a per-level statistic to a data.table column (by reference)

- [`blocked_aux_tables()`](https://pip-technical-team.github.io/pipapi/reference/blocked_aux_tables.md)
  : Get or set the list of blocked auxiliary tables

- [`change_grouped_stats_to_csv()`](https://pip-technical-team.github.io/pipapi/reference/change_grouped_stats_to_csv.md)
  : Change the list-output to dataframe

- [`create_countries_vctr()`](https://pip-technical-team.github.io/pipapi/reference/create_countries_vctr.md)
  : Create countries vectors

- [`create_etag_header()`](https://pip-technical-team.github.io/pipapi/reference/create_etag_header.md)
  : create_etag_header

- [`create_return_cols()`](https://pip-technical-team.github.io/pipapi/reference/create_return_cols.md)
  : helper function to create a list of return columns for various
  pipapi functions

- [`empty_response`](https://pip-technical-team.github.io/pipapi/reference/empty_response.md)
  : Empty response schema

- [`empty_response_cp_poverty`](https://pip-technical-team.github.io/pipapi/reference/empty_response_cp_poverty.md)
  :

  List of two datasets `pov_trend` and `pov_mrv`

- [`empty_response_fg`](https://pip-technical-team.github.io/pipapi/reference/empty_response_fg.md)
  : Dataframe for fill gaps empty response

- [`empty_response_fg_add`](https://pip-technical-team.github.io/pipapi/reference/empty_response_fg_add.md)
  : Dataframe for fill gaps empty response with additional variables

- [`empty_response_grp`](https://pip-technical-team.github.io/pipapi/reference/empty_response_grp.md)
  : Dataframe for grouped empty response

- [`extract_identity()`](https://pip-technical-team.github.io/pipapi/reference/extract_identity.md)
  : Return identity from the version of the data

- [`extract_ppp_date()`](https://pip-technical-team.github.io/pipapi/reference/extract_ppp_date.md)
  : Return the ppp date from the version of the data

- [`extract_release_date()`](https://pip-technical-team.github.io/pipapi/reference/extract_release_date.md)
  : Return the release date from the version of the data

- [`fillin_list()`](https://pip-technical-team.github.io/pipapi/reference/fillin_list.md)
  : Populate a list from same-named objects in the parent frame

- [`filter_md()`](https://pip-technical-team.github.io/pipapi/reference/filter_md.md)
  : Helper function to filter missing data table

- [`get_aux_table()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table.md)
  : Return specified auxiliary data

- [`get_aux_table_ui()`](https://pip-technical-team.github.io/pipapi/reference/get_aux_table_ui.md)
  : Return specified auxiliary data in wide format Helper function to
  the UI

- [`get_caller_names()`](https://pip-technical-team.github.io/pipapi/reference/get_caller_names.md)
  : Get function names on the call stack

- [`get_country_code_subset()`](https://pip-technical-team.github.io/pipapi/reference/get_country_code_subset.md)
  : Subset country_code values based on matches in \*\_code columns and
  country_code

- [`get_ctr_alt_agg()`](https://pip-technical-team.github.io/pipapi/reference/get_ctr_alt_agg.md)
  : Helper function to retrieve the required countries needed to compute
  alternative aggregates requested by user Get countries that belong to
  aggregates requested by the user that are NOT official but alternative
  aggregates. We need to find out missing data estimates only for those
  countries. For instance, if the user requested LAC and AFE, we don't
  care about the the countries with missing data in the LAC because
  their estimates are done implicitly. We DO care about the estimates of
  the missing countries in AFE because we need the explicit SSA
  estimates.

- [`get_from_pipapienv()`](https://pip-technical-team.github.io/pipapi/reference/get_from_pipapienv.md)
  : Get a value from .pipapienv

- [`get_grp_to_compute()`](https://pip-technical-team.github.io/pipapi/reference/get_grp_to_compute.md)
  : Helper function to retrieve the country/year pairs to be computed

- [`get_impl_ctrs()`](https://pip-technical-team.github.io/pipapi/reference/get_impl_ctrs.md)
  : Helper function to retrieve the implicit country surveys present in
  both alternative and official aggregates

- [`get_md_vars()`](https://pip-technical-team.github.io/pipapi/reference/get_md_vars.md)
  : Helper function to retrieve variables needed to handle imputation of
  missing data

- [`get_pipapienv()`](https://pip-technical-team.github.io/pipapi/reference/get_pipapienv.md)
  : Get the entire .pipapienv environment

- [`get_user_alt_gt()`](https://pip-technical-team.github.io/pipapi/reference/get_user_alt_gt.md)
  : Helper function to define user_alt_gt

- [`get_user_x_code()`](https://pip-technical-team.github.io/pipapi/reference/get_user_x_code.md)
  : Helper function to define user\_{var}\_code

- [`get_valid_aux_long_format_tables()`](https://pip-technical-team.github.io/pipapi/reference/get_valid_aux_long_format_tables.md)
  : Return auxiliary tables that support long_format=TRUE

- [`is_empty()`](https://pip-technical-team.github.io/pipapi/reference/is_empty.md)
  : Test whether a vector is length zero and is not NULL

- [`is_forked()`](https://pip-technical-team.github.io/pipapi/reference/is_forked.md)
  : Helper function to determine whether an API call is compute
  intensive and should be forked to a parallel process to avoid blocking
  the main R process

- [`memo_norm()`](https://pip-technical-team.github.io/pipapi/reference/memo_norm.md)
  : momiose and normalize

- [`normalize_args()`](https://pip-technical-team.github.io/pipapi/reference/normalize_args.md)
  : Normalize API query arguments for caching

- [`pipgd_lorenz_curve()`](https://pip-technical-team.github.io/pipapi/reference/pipgd_lorenz_curve.md)
  : Lorenz curve

- [`reporting_level_list`](https://pip-technical-team.github.io/pipapi/reference/reporting_level_list.md)
  : List of valid coverage values

- [`reset_blocked_aux_tables()`](https://pip-technical-team.github.io/pipapi/reference/reset_blocked_aux_tables.md)
  : Reset blocked auxiliary tables to their default values

- [`return_if_exists()`](https://pip-technical-team.github.io/pipapi/reference/return_if_exists.md)
  : Return the rows of the table if they exist in master file

- [`select_off_alt_agg()`](https://pip-technical-team.github.io/pipapi/reference/select_off_alt_agg.md)
  : Helper function to identify how Official and Alternative regions
  should be handled

- [`select_reporting_level()`](https://pip-technical-team.github.io/pipapi/reference/select_reporting_level.md)
  : Filter lookup table rows by reporting level

- [`select_user_aggs()`](https://pip-technical-team.github.io/pipapi/reference/select_user_aggs.md)
  : Helper function to select correct Official Regions

- [`set_in_pipapienv()`](https://pip-technical-team.github.io/pipapi/reference/set_in_pipapienv.md)
  : Set a value in .pipapienv

- [`start_api()`](https://pip-technical-team.github.io/pipapi/reference/start_api.md)
  : Main function to launch the API

- [`ui_cp_charts()`](https://pip-technical-team.github.io/pipapi/reference/ui_cp_charts.md)
  : Country Profiles Charts

- [`ui_cp_download()`](https://pip-technical-team.github.io/pipapi/reference/ui_cp_download.md)
  : Country Profiles Key Indicators download

- [`ui_cp_key_indicators()`](https://pip-technical-team.github.io/pipapi/reference/ui_cp_key_indicators.md)
  : Country Profiles Key Indicators

- [`ui_hp_countries()`](https://pip-technical-team.github.io/pipapi/reference/ui_hp_countries.md)
  : Home Page Country Charts

- [`ui_hp_stacked()`](https://pip-technical-team.github.io/pipapi/reference/ui_hp_stacked.md)
  : Home Page Main Chart

- [`ui_pc_charts()`](https://pip-technical-team.github.io/pipapi/reference/ui_pc_charts.md)
  : Poverty Calculator Main chart

- [`ui_pc_regional()`](https://pip-technical-team.github.io/pipapi/reference/ui_pc_regional.md)
  : Poverty Calculator regional aggregates

- [`ui_svy_meta()`](https://pip-technical-team.github.io/pipapi/reference/ui_svy_meta.md)
  : Data Sources Survey Metadata

- [`unnest_dt_longer()`](https://pip-technical-team.github.io/pipapi/reference/unnest_dt_longer.md)
  : Efficient unnest_longer for data.tables

- [`update_master_file()`](https://pip-technical-team.github.io/pipapi/reference/update_master_file.md)
  : Update master file with the contents of the dataframe

- [`valid_years()`](https://pip-technical-team.github.io/pipapi/reference/valid_years.md)
  : Return available valid years

- [`validate_input_grouped_stats()`](https://pip-technical-team.github.io/pipapi/reference/validate_input_grouped_stats.md)
  : Validate grouped-stats endpoint input values

- [`with_req_timeout()`](https://pip-technical-team.github.io/pipapi/reference/with_req_timeout.md)
  : Evaluate an expression with a timeout

- [`wld_lineup_year()`](https://pip-technical-team.github.io/pipapi/reference/wld_lineup_year.md)
  : lineup year for the world
