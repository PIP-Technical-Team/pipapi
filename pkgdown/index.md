<div class="pip-hero"><p class="pip-kicker">pipapi · Serving</p><h1>Work with the computations behind the PIP API</h1><p class="pip-intro">Run high-level PIP computations in R with authorized source data, or navigate the backend’s endpoints and caching guides.</p><div class="pip-actions"><a href="#installation">Install</a><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

Use pipapi when you need release-specific estimates from a configured local PIP data directory or are developing an API endpoint. The lookup catalog pairs a request with the selected data vintage. Start with a local query, then follow the endpoint and caching guides for service development.

## Installation

This branch uses the development version of wbpip recorded in the package’s `Remotes`.

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipapi@DEV", dependencies = NA)
library(pipapi)
```

For coordinated setup and pinned versions, see the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

pipapi sits at the serving stage. It uses the wbpip estimation engine and release-specific lookups to expose indicators through the PIP API.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/" aria-current="page">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>
