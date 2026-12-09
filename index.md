# Work with the computations behind the PIP API

pipapi · Serving

Run high-level PIP computations in R with authorized source data, or
navigate the backend’s endpoints and caching guides.

[Install](#installation)[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipapi/reference/index.md)

Use pipapi when you need release-specific estimates from a configured
local PIP data directory or are developing an API endpoint. The lookup
catalog pairs a request with the selected data vintage. Start with a
local query, then follow the endpoint and caching guides for service
development.

## Installation

This branch uses the development version of wbpip recorded in the
package’s `Remotes`.

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipapi@DEV", dependencies = NA)
library(pipapi)
```

For coordinated setup and pinned versions, see the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

## Start here

Local computation requires access to a PIP data directory. Supply the
data root for the intended vintage and use the lookup object for that
release.

``` r

lookups <- pipapi::create_versioned_lkups(data_dir)
release <- lookups$latest_release
pipapi::pip(country = "AGO", year = 2000, povline = 3,
            lkup = lookups$versions_paths[[release]])
```

## Guides and reference

### [Local computations](https://pip-technical-team.github.io/pipapi/reference/pip.md)

Inspect inputs, poverty lines and the returned indicators.

### [Endpoints](https://pip-technical-team.github.io/pipapi/articles/new-endpoints.md)

Follow the guide to adding an API endpoint.

### [DuckDB caching](https://pip-technical-team.github.io/pipapi/articles/duckdb-caching.md)

Understand the query cache and backend configuration.

### [Code and data pairing](https://github.com/PIP-Technical-Team/pipapi#code-data-versioning--container-startup-architecture)

Trace the connection between data vintages and package versions.

## Where it fits

pipapi sits at the serving stage. It uses the wbpip estimation engine
and release-specific lookups to expose indicators through the PIP API.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)
