# Extract breakpoint effects

Breakpoint effects, including the steps set by `rw` in
[`rt_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/rt_opts.md),
are the steps of the random walk on log Rt.

## Usage

``` r
extract_breakpoints(samples, data)
```

## Arguments

- samples:

  Extracted stan model (using
  [`rstan::extract()`](https://mc-stan.org/rstan/reference/stanfit-method-extract.html))

- data:

  Stan data list.

## Value

A `<data.table>` with columns: strat, sample, value, or `NULL` if the
model has no breakpoints.
