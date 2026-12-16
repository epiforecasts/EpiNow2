# Build the time-varying state of the reproduction number

The prior of
[`rt_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/rt_opts.md)
applies to the initial Rt. A Gaussian process acts on log Rt
(`gp_on = "R0"`) or on its first differences (`gp_on = "R_t-1"`). A
random walk steps every `rw` days or, if `rw` is 0, at the breakpoints.

## Usage

``` r
rt_state_spec(rt, gp, breakpoints)
```

## Arguments

- rt:

  An `<rt_opts>` object.

- gp:

  A `<gp_opts>` object, or `NULL` for no Gaussian process.

- breakpoints:

  The `breakpoint` column over the observed and forecast window after
  seeding, or `NULL`.

## Value

The internal state specification of Rt, or the prior of `rt` when Rt
does not vary over time.
