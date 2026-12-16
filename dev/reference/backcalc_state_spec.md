# Build the time-varying state of latent infections for back-calculation

Build the time-varying state of latent infections for back-calculation

## Usage

``` r
backcalc_state_spec(gp)
```

## Arguments

- gp:

  A `<gp_opts>` object, or `NULL` for no Gaussian process.

## Value

A state for the log scaling of the shifted reported cases: a Gaussian
process around zero over the whole time series and horizon, or `NULL`
when `gp` is `NULL`.
