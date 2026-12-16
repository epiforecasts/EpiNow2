# Create the stan data of the time-varying states

A parameter with a `<state_spec>` distribution (see
[`new_state()`](https://epiforecasts.io/EpiNow2/dev/reference/new_state.md))
varies over time and keeps the prior of the state for its level. The
hyperparameters of the components are appended as new parameters:
`bp_sd` for a random walk, and `alpha` and `rho` for a Gaussian process.

## Usage

``` r
create_state_data(params, seeding_time, t, horizon)
```

## Arguments

- params:

  A list of `<EpiNow2.params>` without `NULL` distributions, so that
  positions match the stan parameter ids.

- seeding_time, t, horizon:

  The seeding time, total modelled time and forecast horizon, used to
  set the windows of time-varying states.

## Value

A list with `params`, in which each state is replaced by its prior and
followed by the hyperparameters, and `data`, the stan data describing
the states.
