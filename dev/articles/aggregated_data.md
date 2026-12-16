# Modelling temporally aggregated data

Surveillance data are often reported less frequently than daily, for
example as weekly totals. *EpiNow2* models infections and reports on a
daily scale, so the model needs to tell such data apart from daily data
that happen to have missing days. This vignette shows how to prepare
weekly data with
[`fill_missing()`](https://epiforecasts.io/EpiNow2/dev/reference/fill_missing.md),
how the model then accumulates its daily expected reports to match the
data, and what goes wrong if the data are treated as if they were daily.
The same approach applies to other reporting intervals, including
irregular ones. The model options used here are described in the
[examples
vignette](https://epiforecasts.io/EpiNow2/dev/articles/estimate_infections_options.md)
and the data format in the [workflow
vignette](https://epiforecasts.io/EpiNow2/dev/articles/estimate_infections_workflow.md).

## Set up

``` r

library("EpiNow2")
library("data.table")
#> 
#> Attaching package: 'data.table'
#> The following objects are masked from 'package:EpiNow2':
#> 
#>     transpose, wday
#> The following object is masked from 'package:base':
#> 
#>     %notin%
library("ggplot2")
```

``` r

options(mc.cores = 4)
```

## Data

We start from the daily example data in the package and sum it into
weekly totals. We assume that each total is recorded on the last day of
its week.

``` r

daily <- example_confirmed[1:84]
weekly <- copy(daily)
weekly[, confirm := frollsum(confirm, 7)]
weekly <- weekly[seq(7, nrow(weekly), by = 7)]
weekly
#>           date confirm
#>         <Date>   <num>
#>  1: 2020-02-28     647
#>  2: 2020-03-06    3208
#>  3: 2020-03-13   11255
#>  4: 2020-03-20   25922
#>  5: 2020-03-27   39504
#>  6: 2020-04-03   34703
#>  7: 2020-04-10   28384
#>  8: 2020-04-17   25315
#>  9: 2020-04-24   21032
#> 10: 2020-05-01   15490
#> 11: 2020-05-08   10395
#> 12: 2020-05-15    7238
```

The data now have one row per week, with six days missing between
consecutive observations. The model can interpret the missing days in
three ways.

- The missing days are treated as not observed
  (`missing_dates = "ignore"`, the default). The model compares each
  weekly total with the expected reports for that single day. In our
  example this gives daily counts that are too high.
- The missing days are treated as zero (`missing_dates = "zero"`). For
  aggregated data such as ours this is wrong, because it implies that
  reporting was daily but no cases were observed on six days out of
  seven.
- The missing days are accumulated (`missing_dates = "accumulate"`). The
  model sums its expected reports over the missing days and compares the
  sum with the next day that has data. We need this setting for our
  example.

## Preparing the data

To use the `missing_dates = "accumulate"` setting we need to tell the
model which days are accumulated and which contain data. For this, we
use the
[`fill_missing()`](https://epiforecasts.io/EpiNow2/dev/reference/fill_missing.md)
function. It adds the dates missing between observations and an
`accumulate` column that is `TRUE` for days whose expected reports are
added to the next observation. This column can also be set directly to
reflect irregular or changing reporting patterns. We also need to tell
the model how many days are accumulated up to the first data point. In
our case, the first weekly total is the sum of the seven days up to and
including its date, so we set `initial_accumulate = 7` to add those days
at the start. If it is not set and all gaps in the data are the same,
[`fill_missing()`](https://epiforecasts.io/EpiNow2/dev/reference/fill_missing.md)
detects this and reports it with a message.

``` r

weekly_acc <- fill_missing(
  weekly,
  missing_dates = "accumulate",
  initial_accumulate = 7
)
head(weekly_acc, 10)
#> Key: <date>
#>           date confirm accumulate
#>         <Date>   <num>     <lgcl>
#>  1: 2020-02-22      NA       TRUE
#>  2: 2020-02-23      NA       TRUE
#>  3: 2020-02-24      NA       TRUE
#>  4: 2020-02-25      NA       TRUE
#>  5: 2020-02-26      NA       TRUE
#>  6: 2020-02-27      NA       TRUE
#>  7: 2020-02-28     647      FALSE
#>  8: 2020-02-29      NA       TRUE
#>  9: 2020-03-01      NA       TRUE
#> 10: 2020-03-02      NA       TRUE
```

Days with `accumulate = TRUE` have `NA` observations and do not enter
the likelihood. Only the weekly total on the last day of each week does,
and is compared with the expected reports of the model summed over that
week.

For comparison we also prepare the data so that the missing days are
ignored, which is what happens when no `accumulate` column is supplied.

``` r

weekly_ignore <- fill_missing(weekly, missing_dates = "ignore")
#> ! Detected fixed accumulation frequency of 7. This will be used for initial
#>   accumulation. Use `initial_accumulate` to change this behaviour. To silence
#>   this warning, set `initial_accumulate` to 7.
```

## Estimation

Both fits use the same delays, generation time and prior on the initial
reproduction number, and a random walk with weekly steps for the
reproduction number.

``` r

delay <- example_incubation_period + LogNormal(mean = 2, sd = 1, max = 10)
rt <- rt_opts(prior = LogNormal(mean = 2, sd = 1), rw = 7)
```

Weekly data have no day-of-week pattern, so we switch off the
day-of-week effect in the observation model. We reduce the number of
samples from the default to keep the run time of this vignette low. This
should be increased for real analyses. Both fits report divergent
transitions. The posteriors below are therefore illustrative and not
fully converged.

``` r

fit_acc <- estimate_infections(
  weekly_acc,
  generation_time = gt_opts(example_generation_time),
  delays = delay_opts(delay),
  rt = rt,
  gp = NULL,
  obs = obs_opts(week_effect = FALSE),
  forecast = forecast_opts(horizon = 0),
  stan = stan_opts(samples = 500, warmup = 500, chains = 4, control = list(adapt_delta = 0.9))
)
#> Returning NA: this distribution has uncertain parameters.
#> ℹ Resolve the uncertainty first with `fix_parameters()`.
#> This message is displayed once every 8 hours.
#> Warning: There were 52 divergent transitions after warmup. See
#> https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
#> to find out why this is a problem and how to eliminate them.
#> Warning: Examine the pairs() plot to diagnose sampling problems
#> Warning: The largest R-hat is 1.12, indicating chains have not mixed.
#> Running the chains for more iterations may help. See
#> https://mc-stan.org/misc/warnings.html#r-hat
#> Warning: Bulk Effective Samples Size (ESS) is too low, indicating posterior means and medians may be unreliable.
#> Running the chains for more iterations may help. See
#> https://mc-stan.org/misc/warnings.html#bulk-ess
#> Warning: Tail Effective Samples Size (ESS) is too low, indicating posterior variances and tail quantiles may be unreliable.
#> Running the chains for more iterations may help. See
#> https://mc-stan.org/misc/warnings.html#tail-ess
```

``` r

fit_ignore <- estimate_infections(
  weekly_ignore,
  generation_time = gt_opts(example_generation_time),
  delays = delay_opts(delay),
  rt = rt,
  gp = NULL,
  obs = obs_opts(week_effect = FALSE),
  forecast = forecast_opts(horizon = 0),
  stan = stan_opts(samples = 500, warmup = 500, chains = 4, control = list(adapt_delta = 0.9))
)
#> Warning: There were 28 divergent transitions after warmup. See
#> https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
#> to find out why this is a problem and how to eliminate them.
#> Warning: Examine the pairs() plot to diagnose sampling problems
#> Warning: The largest R-hat is 1.07, indicating chains have not mixed.
#> Running the chains for more iterations may help. See
#> https://mc-stan.org/misc/warnings.html#r-hat
#> Warning: Bulk Effective Samples Size (ESS) is too low, indicating posterior means and medians may be unreliable.
#> Running the chains for more iterations may help. See
#> https://mc-stan.org/misc/warnings.html#bulk-ess
#> Warning: Tail Effective Samples Size (ESS) is too low, indicating posterior variances and tail quantiles may be unreliable.
#> Running the chains for more iterations may help. See
#> https://mc-stan.org/misc/warnings.html#tail-ess
```

## Comparing the results

The infections estimated by the accumulating fit are on the daily scale.
We can check this by plotting them against the daily series.

``` r

infections <- rbind(
  summary(fit_acc, type = "parameters", params = "infections")[
    , model := "accumulate"
  ],
  summary(fit_ignore, type = "parameters", params = "infections")[
    , model := "ignore"
  ]
)
ggplot(infections, aes(x = date, fill = model)) +
  geom_ribbon(aes(ymin = lower_90, ymax = upper_90), alpha = 0.3) +
  geom_line(aes(y = median, colour = model)) +
  geom_point(
    data = daily, aes(x = date, y = confirm), inherit.aes = FALSE, size = 0.8
  ) +
  theme_minimal() +
  labs(x = "Date", y = "Infections", colour = "Missing dates", fill = "Missing dates")
```

![plot of chunk
compare-infections](aggregated_data-compare-infections-1.png)

plot of chunk compare-infections

When the missing days are ignored, the model compares each weekly total
with a single day of expected reports. The corresponding estimates are
therefore much higher. When accumulating, on the other hand, estimates
can be read against the daily data, shown as points.

The reproduction number estimates are similar in shape because the two
models mostly differ by a constant scale, but the accumulating fit gives
lower values in the weeks around the peak and wider intervals towards
the end.

``` r

rts <- rbind(
  summary(fit_acc, type = "parameters", params = "R")[, model := "accumulate"],
  summary(fit_ignore, type = "parameters", params = "R")[, model := "ignore"]
)
ggplot(rts, aes(x = date, fill = model)) +
  geom_ribbon(aes(ymin = lower_90, ymax = upper_90), alpha = 0.3) +
  geom_line(aes(y = median, colour = model)) +
  geom_hline(yintercept = 1, linetype = 2) +
  theme_minimal() +
  labs(x = "Date", y = "R", colour = "Missing dates", fill = "Missing dates")
```

![plot of chunk compare-R](aggregated_data-compare-R-1.png)

plot of chunk compare-R

## Other reporting patterns

The same mechanism handles data reported at irregular intervals, for
example every few days. `fill_missing(missing_dates = "accumulate")`
marks every unreported day, and the model accumulates across the gaps.
In that case `initial_accumulate` should be set to the number of days
that the first observation covers. Observations that are present but
`NA` can be accumulated in the same way with
`missing_obs = "accumulate"`.

Estimates from
[`summary()`](https://epiforecasts.io/EpiNow2/dev/reference/summary.epinow.md)
and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) are on the
daily scale of the model. Weekly estimates can be obtained by summing
the daily estimates, for example from
[`get_samples()`](https://epiforecasts.io/EpiNow2/dev/reference/get_samples.md).
