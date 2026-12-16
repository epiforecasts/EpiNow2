# Build a Gaussian process component

Build a Gaussian process component

## Usage

``` r
gp_component(gp, diff)
```

## Arguments

- gp:

  A `<gp_opts>` object of Gaussian process settings.

- diff:

  Logical, whether the Gaussian process acts on first differences
  (`TRUE`) or on the level itself (`FALSE`).

## Value

A component list for
[`new_state()`](https://epiforecasts.io/EpiNow2/dev/reference/new_state.md).
