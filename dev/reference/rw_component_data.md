# Stan data of a random walk component

Stan data of a random walk component

## Usage

``` r
rw_component_data(comp, segs, span)
```

## Arguments

- comp:

  A random walk component (see
  [`rw_component()`](https://epiforecasts.io/EpiNow2/dev/reference/rw_component.md)).

- segs:

  The segments of the state, from
  [`state_segments()`](https://epiforecasts.io/EpiNow2/dev/reference/state_segments.md).

- span:

  The windows of the state, from
  [`state_window()`](https://epiforecasts.io/EpiNow2/dev/reference/state_window.md).

## Value

A list of the fields of the component in the stan data, with `type`
(`"rw"`), `params`, its hyperparameters, and `n_values`, its number of
levels. Ids (`rw_sd_id`) count from the first hyperparameter of the
component and `comp_seg_value` from its first level.
