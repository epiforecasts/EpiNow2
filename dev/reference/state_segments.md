# Segments of time points over which a state is constant

A state with a Gaussian process changes at every time point of its free
window. A state made only of random walks changes at their knots. After
the free window it holds its last value. The model applies the inverse
link once per segment.

## Usage

``` r
state_segments(components, span)
```

## Arguments

- components:

  The components of the state (see
  [`new_state()`](https://epiforecasts.io/EpiNow2/dev/reference/new_state.md)).

- span:

  The windows of the state, from
  [`state_window()`](https://epiforecasts.io/EpiNow2/dev/reference/state_window.md).

## Value

A list with `start`, the first time point of each segment, and `seg`,
the segment of each time point of the trajectory.
