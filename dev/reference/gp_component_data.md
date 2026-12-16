# Stan data of a Gaussian process component

Stan data of a Gaussian process component

## Usage

``` r
gp_component_data(comp, segs, span, name)
```

## Arguments

- comp:

  A Gaussian process component (see
  [`gp_component()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_component.md)).

- segs:

  The segments of the state, from
  [`state_segments()`](https://epiforecasts.io/EpiNow2/dev/reference/state_segments.md).

- span:

  The windows of the state, from
  [`state_window()`](https://epiforecasts.io/EpiNow2/dev/reference/state_window.md).

- name:

  The name of the state, used in error messages.

## Value

A list of the fields of the component in the stan data, with `type`
(`"gp"`), `params`, its hyperparameters, and `n_values`, its number of
values. Ids (`gp_alpha_id`, `gp_rho_id`) count from the first
hyperparameter of the component and `comp_seg_value` from its first
value.
