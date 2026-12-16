# Detect a fixed gap between dates

Returns the gap in days if all gaps between consecutive dates (within
each group in `by`) are equal and greater than one, and tells the user
that it will be used for initial accumulation. Otherwise returns `NULL`.

## Usage

``` r
detect_accumulation_frequency(data, by)
```

## Arguments

- data:

  Data frame with a `date` column. The other columns depend on the model
  that the data are to be used, e.g.
  [`estimate_infections()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_infections.md)
  or
  [`estimate_secondary()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_secondary.md).
  See the documentation there for the expected format. The data must not
  already have an `accumulate` function, otherwise the function will
  fail with an error.

- by:

  Character vector. Name(s) of any additional column(s) where data
  processing should be done separately for each value in the column.
  This is useful when using data representing e.g. multiple geographies.
  If NULL (default) no such grouping is done.

## Value

A single gap in days, or `NULL`.
