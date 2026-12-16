# Kernel type of a Gaussian process as used in the Stan model

Kernel type of a Gaussian process as used in the Stan model

## Usage

``` r
gp_kernel_type(kernel)
```

## Arguments

- kernel:

  Character, the kernel set in
  [`gp_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_opts.md).

## Value

An integer: 0 for squared exponential, 1 for periodic, and 2 for Matern
(including Ornstein-Uhlenbeck).
