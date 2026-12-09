# Lorenz curve

Returns the Lorenz curve. User provides the cumulative welfare and
cumulative weight, as well as the number of points on the lorenz curve
required. By default, the best fitting Lorenz parameterization
(quadratic or beta) is selected.

## Usage

``` r
pipgd_lorenz_curve(welfare = NULL, weight = NULL, lorenz = NULL, n_bins = 100)
```

## Arguments

- welfare:

  numeric vector of cumulative share of welfare (income/consumption)

- weight:

  numeric vector of cumulative share of the population

- lorenz:

  either "lb" or "lq"

- n_bins:

  atomic double vector of length 1: number of points on the lorenz curve

## Value

Returns a list which contains:

- numeric lorenz curve,

- corresponding points on x-axis,

- whether lq or lb parameterization, and

- if `complete=TRUE`, also returns all params.

## Examples

``` r
if (FALSE) { # \dontrun{
# Example 1: Generating a Lorenz Curve with default settings
pipgd_lorenz_curve(welfare = pip_gd$L,
                   weight = pip_gd$P)

# Example 2: Specifying the number of bins for the Lorenz Curve
pipgd_lorenz_curve(welfare = pip_gd$L,
                   weight = pip_gd$P,
                   n_bins = 50)

# Example 3: Using pre-calculated parameters
use_params <- pipgd_params(welfare = pip_gd$L,
                           weight = pip_gd$P)
pipgd_lorenz_curve(params = use_params)


# Example 4: Generating Lorenz Curve with a specific Lorenz model(e.g. Lorenz beta)
pipgd_lorenz_curve(params = use_params,
                   lorenz = "lb")
} # }
```
