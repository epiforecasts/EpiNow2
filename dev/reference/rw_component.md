# Build a random walk component

The walk acts on first differences and steps at each knot.

## Usage

``` r
rw_component(knots, sd = Normal(mean = 0, sd = 0.1))
```

## Arguments

- knots:

  Integer vector of the time points at which the walk steps.

- sd:

  A `<dist_spec>` giving the prior on the standard deviation of the
  steps.

## Value

A component list for
[`new_state()`](https://epiforecasts.io/EpiNow2/dev/reference/new_state.md).
