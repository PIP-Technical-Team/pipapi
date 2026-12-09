<div class="pip-hero"><p class="pip-kicker">pipapi · Serving</p><h1>Work with the computations behind the PIP API</h1><p class="pip-intro">Run high-level PIP computations in R with authorized source data, or navigate the backend’s endpoints and caching guides.</p><div class="pip-actions"><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

## Start here

Local computation requires access to a PIP data directory. Supply the data root for the intended vintage and use the lookup object for that release.

```r
lookups <- pipapi::create_versioned_lkups(data_dir)
release <- lookups$latest_release
pipapi::pip(country = "AGO", year = 2000, povline = 3,
            lkup = lookups$versions_paths[[release]])
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="reference/pip.html">Local computations</a></h3><p>Inspect inputs, poverty lines and the returned indicators.</p></div>
<div class="pip-card"><h3><a href="articles/new-endpoints.html">Endpoints</a></h3><p>Follow the guide to adding an API endpoint.</p></div>
<div class="pip-card"><h3><a href="articles/duckdb-caching.html">DuckDB caching</a></h3><p>Understand the query cache and backend configuration.</p></div>
<div class="pip-card"><h3><a href="https://github.com/PIP-Technical-Team/pipapi#code-data-versioning--container-startup-architecture">Code and data pairing</a></h3><p>Trace the connection between data vintages and package versions.</p></div>
</div>

## Installation

For a coordinated installation, use the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
