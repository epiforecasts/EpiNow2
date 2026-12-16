# Names of parameters reported as trajectories

Parameters made with `trajectory = TRUE` in
[`make_param()`](https://epiforecasts.io/EpiNow2/dev/reference/make_param.md)
are reported over time. Their sampled levels are left out of scalar
summaries.

## Usage

``` r
trajectory_param_names(stan_data)
```

## Arguments

- stan_data:

  The stan data list, as returned by
  [`create_stan_params()`](https://epiforecasts.io/EpiNow2/dev/reference/create_stan_params.md)
  (or the `args` of a fit).

## Value

A character vector of parameter names.
