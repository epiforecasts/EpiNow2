# Place component ids and values among those of all components

Hyperparameters follow the parameters in the order of the components.
Gaussian process values are stored after the levels of all random walks.

## Usage

``` r
place_components(comps, n_params)
```

## Arguments

- comps:

  A list of outputs of
  [`rw_component_data()`](https://epiforecasts.io/EpiNow2/dev/reference/rw_component_data.md)
  or
  [`gp_component_data()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_component_data.md),
  in the order of the states and their components.

- n_params:

  The number of parameters before the hyperparameters.

## Value

`comps`, with ids and `comp_seg_value` shifted to their positions among
all parameters and all stored component values.
