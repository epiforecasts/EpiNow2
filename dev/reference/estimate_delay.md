# Estimate a Delay Distribution

**\[deprecated\]** Estimate a log normal delay distribution from a
vector of integer delays.

**This function is deprecated and now errors.** Please use
[`estimate_dist()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_dist.md)
instead, which provides better handling of censoring and truncation.

## Usage

``` r
estimate_delay(delays, ...)
```

## Arguments

- delays:

  Integer vector of delays

- ...:

  Not used. Accepted so that calls using arguments of the former
  interface reach the deprecation error.

## Value

Does not return. Errors with a deprecation message.

## See also

[`estimate_dist()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_dist.md)
for the recommended replacement

## Examples

``` r
# See ?estimate_dist and vignette("estimate_dist_workflow") for
# date-based usage
```
