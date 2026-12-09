# Project Context

Additional context for Copilot and the Compound GPID plugin. Edit freely
— this file is committed to git and shared with the team.

## Data Sources

## Domain Rules

- **Pairing-filtered container startup**: Each
  [pipapi](https://pip-technical-team.github.io/pipapi) container serves
  one `(schema, pipapi_version)` pairing from `pairing.yml`. Startup in
  `main.R` must pass the pairing’s explicit folder list
  ([`read_pairing_vintages()`](https://pip-technical-team.github.io/pipapi/reference/read_pairing_vintages.md) +
  [`build_vintage_pattern()`](https://pip-technical-team.github.io/pipapi/reference/build_vintage_pattern.md)
  or `vintage_folders`) and explicit `schema` (`"new-lineup"` or
  `"pre-lineup"`) to
  [`create_versioned_lkups()`](https://pip-technical-team.github.io/pipapi/reference/create_versioned_lkups.md),
  never scanning all of `/Data` or relying on the legacy `2025-05-01`
  date cutoff
  ([`use_new_lineup_version()`](https://pip-technical-team.github.io/pipapi/reference/use_new_lineup_version.md)).
- **Lookup version synchronization**: In
  [`create_versioned_lkups()`](https://pip-technical-team.github.io/pipapi/reference/create_versioned_lkups.md),
  `lkups$versions` and `names(lkups$versions_paths)` must remain
  strictly identical after per-vintage
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html) filtering to
  satisfy `.cache_v2_prepare_lkups()`.
- **Frozen pairing SHA tagging**: Historical
  [pipapi](https://pip-technical-team.github.io/pipapi) commits bound in
  `pairing.yml` with `.900x` dev versions (e.g.,
  `089c3fc877e003259694fb9b6aef8626a317bb53`) must be git-tagged
  directly on the frozen commit SHA (`v1.3.22`) rather than creating a
  new commit that edits `DESCRIPTION`.

## Work in Progress

## Workspace Notes

## Wiki Configuration
