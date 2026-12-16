# Stan data of one time-varying state

Stan data of one time-varying state

## Usage

``` r
state_data(param, id, seeding_time, t, horizon)
```

## Arguments

- param:

  An `<EpiNow2.params>` with a `<state_spec>` distribution.

- id:

  The stan parameter id of `param`.

- seeding_time, t, horizon:

  The seeding time, total modelled time and forecast horizon, used to
  set the windows of time-varying states.

## Value

`NULL` if no component varies within the free window of the state.
Otherwise a list of the fields of the state in the stan data, and
`components`, a list with the output of
[`rw_component_data()`](https://epiforecasts.io/EpiNow2/dev/reference/rw_component_data.md)
or
[`gp_component_data()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_component_data.md)
for each component.
