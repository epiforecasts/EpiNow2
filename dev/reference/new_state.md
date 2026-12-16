# Construct the internal specification of a time-varying state

A state is a parameter that varies over time. On the link scale, its
trajectory is a level plus the sum of its components.

## Usage

``` r
new_state(
  prior,
  prior_on = c("mean", "initial"),
  components = list(),
  future = "latest",
  link = c("log", "identity")
)
```

## Arguments

- prior:

  A `<dist_spec>` giving the prior of the state.

- prior_on:

  Character, where `prior` applies: `"mean"` (the level) or `"initial"`
  (the initial value of the trajectory).

- components:

  A list of components, each built by
  [`gp_component()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_component.md)
  or
  [`rw_component()`](https://epiforecasts.io/EpiNow2/dev/reference/rw_component.md).

- future:

  What the trajectory does over the forecast horizon, as in
  [`rt_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/rt_opts.md):
  `"latest"`, `"project"`, `"estimate"`, or an integer giving the time
  point, relative to the end of the data, from which it is held.

- link:

  Character, the scale on which the components add: `"log"` or
  `"identity"`.

## Value

A `<state_spec>` object.
