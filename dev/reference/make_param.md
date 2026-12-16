# Internal function to create a parameter list

Internal function to create a parameter list

## Usage

``` r
make_param(name, dist = NULL, lower_bound = -Inf, trajectory = FALSE)
```

## Arguments

- name:

  Character, name of the parameter

- dist:

  `<dist_spec>` or `<state_spec>`, the (possibly time-varying)
  distribution of the parameter; default: NULL

- lower_bound:

  Numeric, lower bound for the parameter; default: -Inf

- trajectory:

  Logical, whether the model reports the parameter over time. Only such
  a parameter may have a time-varying state. Its level is not reported
  as a scalar; default: `FALSE`

## Value

A list with the parameter details, classed as "EpiNow2.param"
