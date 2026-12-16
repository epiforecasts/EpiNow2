# Number of time points modelled by the Gaussian process

A Gaussian process on first differences has one point fewer than its
free window.

## Usage

``` r
gp_noise_terms(stan_data)
```

## Arguments

- stan_data:

  A list of Stan data as returned by
  [`create_stan_data()`](https://epiforecasts.io/EpiNow2/dev/reference/create_stan_data.md),
  with one Gaussian process.

## Value

An integer giving the number of time points.
