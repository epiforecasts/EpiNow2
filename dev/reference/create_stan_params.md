# Create parameters for stan

Create parameters for stan

## Usage

``` r
create_stan_params(
  params,
  seeding_time = 0L,
  t = NA_integer_,
  horizon = NA_integer_
)
```

## Arguments

- params:

  A list of `<EpiNow2.params>` as created by
  [`make_param()`](https://epiforecasts.io/EpiNow2/dev/reference/make_param.md)

- seeding_time, t, horizon:

  The seeding time, total modelled time and forecast horizon, used to
  set the windows of time-varying states.

## Value

A list of variables as expected by the stan model
