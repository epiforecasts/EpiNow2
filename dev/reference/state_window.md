# Windows over which a state varies and is centred

Windows over which a state varies and is centred

## Usage

``` r
state_window(future, spans_seeding, seeding_time, t, horizon)
```

## Arguments

- future:

  The `future` setting of the state (see
  [`new_state()`](https://epiforecasts.io/EpiNow2/dev/reference/new_state.md)).

- spans_seeding:

  Logical, whether the state spans the seeding period (as latent
  infections do) or only the observed period and forecast horizon.

- seeding_time, t, horizon:

  The seeding time, total modelled time and forecast horizon, used to
  set the windows of time-varying states.

## Value

A list with `length`, the trajectory length; `n_free`, the number of
time points before the state holds its last value; and `n_centre`, the
number over which differenced components are centred (the observed
window, or `n_free` if shorter).
