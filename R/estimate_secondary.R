# nolint start: line_length_linter.
#' Estimate a Secondary Observation from a Primary Observation
#'
#' @description
#' Estimates the relationship between a primary and secondary observation, for
#' example hospital admissions and deaths or hospital admissions and bed
#' occupancy. See [secondary_opts()] for model structure options. See parameter
#' documentation for model defaults and options. See the examples for case
#' studies using synthetic data.
#'
#' A fit from `estimate_secondary()` can be passed to [forecast_secondary()]
#' to forecast the secondary observation from observed or forecast primary
#' observations. To simulate a secondary observation from a primary
#' observation with fixed delay and scaling parameters, without fitting a
#' model, use [simulate_secondary()]. See
#' `vignette("estimate_secondary", package = "EpiNow2")` for the model
#' definition and
#' `vignette("forecasting_multiple_data_streams", package = "EpiNow2")` for a
#' worked example that uses all three functions.
#'
#' @param secondary A call to [secondary_opts()] or a list containing the
#' following  binary variables: cumulative, historic, primary_hist_additive,
#' current, primary_current_additive. These parameters control the structure of
#' the secondary model, see [secondary_opts()] for details.
#'
#' @param delays A call to [delay_opts()] defining delay distributions between
#' primary and secondary observations See the documentation of [delay_opts()]
#' for details. By default a diffuse prior  is assumed with a mean of 14 days
#' and standard deviation of 7 days (with a standard deviation of 0.5 and 0.25
#' respectively on the log scale).
#'
#' @param data A `<data.frame>` containing the `date` of report and both
#' `primary` and `secondary` reports. `primary` and `secondary` must be
#' non-negative numeric, and `date` must be in date format with no missing
#' (`NA`) entries; data that does not meet these requirements is rejected
#' with an informative error before model fitting starts. Optionally this
#' can also have a logical `accumulate` column which indicates whether data
#' should be added to the next data point. This is useful when modelling
#' e.g. weekly incidence data. See also the [fill_missing()] function which
#' helps add the `accumulate` column with the desired properties when dealing
#' with non-daily data. If any accumulation is done this happens after
#' truncation as specified by the `truncation` argument.
#'
#' @param model A compiled stan model to override the default model. May be
#' useful for package developers or those developing extensions.
#'
#' @param priors A `<data.frame>` of named priors to be used in model fitting
#' rather than the defaults supplied from other arguments. This is typically
#' useful if wanting to inform an estimate from the posterior of another model
#' fit.
#'
#' @param burn_in Integer, defaults to 14 days. The number of data points to
#' use for estimation but not to fit to at the beginning of the time series.
#' This must be less than the number of observations in `data`; a `burn_in`
#' greater than or equal to `nrow(data)` is rejected with an error.
#'
#' @param weigh_delay_priors Logical. If TRUE, all delay distribution priors
#' will be weighted by the number of observation data points, in doing so
#' approximately placing an independent prior at each time step and usually
#' preventing the posteriors from shifting. If FALSE (default), no weight will
#' be applied, i.e. delay distributions will be treated as a single
#' parameters.
#'
#' @param verbose Logical, should model fitting progress be returned. Defaults
#' to [interactive()].
#'
#' @return An `<estimate_secondary>` object containing:
#'
#' - `fit`: The stan fit object.
#' - `args`: A list of arguments used for fitting (stan data).
#' - `observations`: The input data (`<data.frame>`).
#'
#' @seealso [forecast_secondary()] [simulate_secondary()] [get_samples()]
#' [get_predictions()] [get_parameters()]
#' @export
#' @inheritParams estimate_infections
#' @inheritParams update_secondary_args
#' @inheritParams calc_CrIs
#' @importFrom rstan sampling
#' @importFrom lubridate wday
#' @importFrom data.table as.data.table merge.data.table nafill
#' @importFrom utils modifyList
#' @importFrom checkmate assert_class assert_numeric assert_data_frame
#' assert_logical
#' @importFrom cli cli_abort col_red
#' @examples
#' \donttest{
#' # set number of cores to use
#' old_opts <- options()
#' options(mc.cores = ifelse(interactive(), 4, 1))
#'
#' # load data.table for manipulation
#' library(data.table)
#'
#' #### Incidence data example ####
#'
#' # make some example secondary incidence data
#' cases <- example_confirmed
#' cases <- as.data.table(cases)[, primary := confirm]
#' # Assume that only 40 percent of cases are reported
#' cases[, scaling := 0.4]
#' # Parameters of the assumed log normal delay distribution
#' cases[, meanlog := 1.8][, sdlog := 0.5]
#'
#' # Simulate secondary cases
#' cases <- convolve_and_scale(cases, type = "incidence")
#' #
#' # fit model to example data specifying a weak prior for fraction reported
#' # with a secondary case
#' inc <- estimate_secondary(cases[1:60],
#'   obs = obs_opts(scale = Normal(mean = 0.2, sd = 0.2), week_effect = FALSE)
#' )
#' plot(inc, primary = TRUE)
#'
#' # forecast future secondary cases from primary
#' inc_preds <- forecast_secondary(
#'   inc, cases[seq(61, .N)][, value := primary]
#' )
#' plot(inc_preds, new_obs = cases, from = "2020-05-01")
#'
#' #### Prevalence data example ####
#'
#' # make some example prevalence data
#' cases <- example_confirmed
#' cases <- as.data.table(cases)[, primary := confirm]
#' # Assume that only 30 percent of cases are reported
#' cases[, scaling := 0.3]
#' # Parameters of the assumed log normal delay distribution
#' cases[, meanlog := 1.6][, sdlog := 0.8]
#'
#' # Simulate secondary cases
#' cases <- convolve_and_scale(cases, type = "prevalence")
#'
#' # fit model to example prevalence data
#' prev <- estimate_secondary(cases[1:100],
#'   secondary = secondary_opts(type = "prevalence"),
#'   obs = obs_opts(
#'     week_effect = FALSE,
#'     scale = Normal(mean = 0.4, sd = 0.1)
#'   )
#' )
#' plot(prev, primary = TRUE)
#'
#' # forecast future secondary cases from primary
#' prev_preds <- forecast_secondary(
#'   prev, cases[seq(101, .N)][, value := primary]
#' )
#' plot(prev_preds, new_obs = cases, from = "2020-06-01")
#'
#' options(old_opts)
#' }
# nolint end: line_length_linter.
estimate_secondary <- function(data,
                               secondary = secondary_opts(),
                               delays = delay_opts(
                                 LogNormal(
                                   meanlog = Normal(2.5, 0.5),
                                   sdlog = Normal(0.47, 0.25),
                                   max = 30
                                 ),
                                 weight_prior = FALSE
                               ),
                               truncation = trunc_opts(),
                               obs = obs_opts(),
                               stan = stan_opts(),
                               burn_in = 14,
                               CrIs = c(0.2, 0.5, 0.9),
                               priors = NULL,
                               model = NULL,
                               weigh_delay_priors = FALSE,
                               verbose = interactive()) {
  # Validate the inputs
  check_reports_valid(data, model = "estimate_secondary")
  assert_class(secondary, "secondary_opts")
  assert_class(delays, "delay_opts")
  assert_class(truncation, "trunc_opts")
  assert_class(obs, "obs_opts")
  assert_numeric(burn_in, lower = 0)
  assert_numeric(CrIs, lower = 0, upper = 1)
  assert_data_frame(priors, null.ok = TRUE)
  assert_class(model, "stanfit", null.ok = TRUE)
  assert_logical(weigh_delay_priors)
  assert_logical(verbose)

  reports <- as.data.table(data)

  secondary_reports <-
    reports[, list(date, confirm = secondary)]

  ## fill in missing data (required if fitting to prevalence)
  secondary_reports[, lookup := seq_len(.N)]
  complete_secondary <- secondary_reports[!is.na(confirm)]
  ## fill down
  secondary_reports[, confirm := nafill(confirm, type = "locf")]
  ## fill any early data up
  secondary_reports[, confirm := nafill(confirm, type = "nocb")]

  # Ensure that reports and secondary_reports are aligned
  reports <- merge.data.table(
    reports, secondary_reports[, list(date)],
    by = "date"
  )

  if (burn_in >= nrow(reports)) {
    cli_abort(
      c(
        "!" = "{.var burn_in} is {col_red(\"greater or equal to the number of
        observations\")}.",
        "i" = "Supply a {.var burn_in} less than the number of observations."
      )
    )
  }
  # observation and control data
  accumulate <- get_accumulate(reports)
  stan_data <- list(
    t = nrow(reports),
    primary = reports$primary,
    obs = secondary_reports$confirm,
    obs_time = complete_secondary[lookup > burn_in]$lookup - burn_in,
    lt = sum(complete_secondary$lookup > burn_in),
    burn_in = burn_in,
    seeding_time = 0,
    any_accumulate = as.integer(any(accumulate)),
    accumulate = as.integer(accumulate)
  )
  # secondary model options
  stan_data <- c(stan_data, secondary)
  # delay data
  stan_data <- c(stan_data, create_stan_delays(
    reporting = delays,
    truncation = truncation,
    time_points = stan_data$t
  ))

  # observation model data
  stan_data <- c(stan_data, create_obs_model(obs, dates = reports$date))

  params <- list(
    make_param("fraction_observed", obs$scale, lower_bound = 0),
    make_param("reporting_overdispersion", obs$dispersion, lower_bound = 0)
  )

  stan_data <- c(stan_data, create_stan_params(params))

  # update data to use specified priors rather than defaults
  stan_data <- update_secondary_args(stan_data,
    priors = priors, verbose = verbose
  )

  fit <- fit_estimate_model(
    stan = stan,
    data = stan_data,
    init = create_initial_conditions(stan_data, params),
    model = "estimate_secondary",
    time_points = stan_data$t
  )

  new_epinowfit(
    fit = fit,
    args = stan_data,
    observations = reports,
    class = "estimate_secondary"
  )
}

#' Update estimate_secondary default priors
#'
#' @description
#' This functions allows the user to more easily specify data driven or model
#'   based priors for [estimate_secondary()] from example from previous model
#'   fits using a `<data.frame>` to overwrite other default settings. Note that
#'   default settings are still required.
#'
#' @param data A list of data and arguments as returned by `create_stan_data()`.
#'
#' @param priors A `<data.frame>` of named priors to be used in model fitting
#'   rather than the defaults supplied from other arguments. This is typically
#'   useful if wanting to inform a estimate from the posterior of another model
#'   fit. Priors that are currently use to update the defaults are the scaling
#'   fraction ("fraction_observed"), and delay parameters ("delay_params"). The
#'   `<data.frame>` should have the following variables: `variable`, `mean`, and
#'   `sd`.
#'
#' @return A list as produced by `create_stan_data()`.
#' @export
#' @inheritParams create_stan_args
#' @importFrom data.table as.data.table
#' @importFrom cli cli_inform cli_warn
#' @examples
#' priors <- data.frame(variable = "fraction_observed", mean = 3, sd = 1)
#' data <- list(obs_scale_mean = 4, obs_scale_sd = 3)
#' update_secondary_args(data, priors)
update_secondary_args <- function(data, priors, verbose = TRUE) {
  priors <- as.data.table(priors)
  if (!missing(priors) && !is.null(priors) && nrow(priors) > 0) {
    if (verbose) {
      cli_inform(
        "Replacing specified priors with those passed through the
        {.var prior} dataframe."
      )
    }
    # replace scaling if present in the prior
    fraction_observed <- priors[
      grepl("fraction_observed", variable, fixed = TRUE)
    ]
    if (nrow(fraction_observed) > 0) {
      data$obs_scale_mean <- as.array(signif(fraction_observed$mean, 3))
      data$obs_scale_sd <- as.array(signif(fraction_observed$sd, 3))
    }
    # replace delay parameters if present
    delay_params <- priors[grepl("delay_params", variable, fixed = TRUE)]
    if (nrow(delay_params) > 0) {
      if (is.null(data$delay_params_mean)) {
        cli_warn(
          c(
            "!" = "Cannot replace delay distribution parameters.",
            "i" = "No default has been set."
          )
        )
      }
      data$delay_params_mean <- as.array(signif(delay_params$mean, 3))
      data$delay_params_sd <- as.array(signif(delay_params$sd, 3))
    }
    reporting_overdispersion <- priors[
      grepl("reporting_overdispersion", variable, fixed = TRUE)
    ]
    if (nrow(reporting_overdispersion) > 0) {
      data$dispersion_mean <- signif(reporting_overdispersion$mean, 3)
      data$dispersion_sd <- signif(reporting_overdispersion$sd, 3)
    }
  }
  data
}

#' Plot method for estimate_secondary
#'
#' @description
#' `plot` method for class "estimate_secondary".
#'
#' @param x A list of output as produced by `estimate_secondary`
#'
#' @param primary Logical, defaults to `FALSE`. Should `primary` reports also
#' be plot?
#'
#' @param from Date object indicating when to plot from.
#'
#' @param to Date object indicating when to plot up to.
#'
#' @param new_obs A `<data.frame>` containing the columns `date` and `secondary`
#' which replace the secondary observations stored in the `estimate_secondary`
#' output.
#'
#' @param ... Pass additional arguments to plot function. Not currently in use.
#'
#' @return A `ggplot` object.
#'
#' @seealso [estimate_secondary()]
#' @method plot estimate_secondary
#' @importFrom ggplot2 ggplot aes geom_col geom_point labs scale_x_date
#' @importFrom ggplot2 scale_y_continuous theme theme_bw
#' @importFrom data.table as.data.table merge.data.table
#' @export
plot.estimate_secondary <- function(x, primary = FALSE,
                                    from = NULL, to = NULL,
                                    new_obs = NULL,
                                    ...) {
  predictions <- get_predictions(x)
  predictions <- merge(predictions, x$observations, by = "date", all = TRUE)

  if (!is.null(new_obs)) {
    new_obs <- as.data.table(new_obs)
    new_obs <- new_obs[, .(date, secondary)]
    predictions <- predictions[, secondary := NULL]
    predictions <- merge.data.table(
      predictions, new_obs,
      all = TRUE, by = "date"
    )
  }
  if (!is.null(from)) {
    predictions <- predictions[date >= from]
  }
  if (!is.null(to)) {
    predictions <- predictions[date <= to]
  }

  p <- ggplot(predictions, aes(x = date, y = secondary)) +
    geom_col(
      fill = "grey", col = "white",
      show.legend = FALSE, na.rm = TRUE
    )

  if (primary) {
    p <- p +
      geom_point(
        data = predictions,
        aes(y = primary),
        alpha = 0.4, size = 0.8
      ) +
      geom_line(
        data = predictions,
        aes(y = primary), alpha = 0.4
      )
  }
  p <- plot_CrIs(p, extract_CrIs(predictions),
    alpha = 0.6, linewidth = 1
  )
  p +
    theme_bw() +
    labs(y = "Reports per day", x = "Date") +
    scale_x_date(date_breaks = "week", date_labels = "%b %d") +
    scale_y_continuous(labels = comma) +
    theme(axis.text.x = ggplot2::element_text(angle = 90))
}

#' Plot method for forecast_secondary objects
#'
#' @description
#' Plot method for forecast secondary observations.
#'
#' @inheritParams plot.estimate_secondary
#' @method plot forecast_secondary
#' @export
plot.forecast_secondary <- function(x, primary = FALSE,
                                    from = NULL, to = NULL,
                                    new_obs = NULL,
                                    ...) {
  plot.estimate_secondary(x, primary, from, to, new_obs, ...)
}

#' Convolve and scale a time series
#'
#' This applies a lognormal convolution with given, potentially time-varying
#' parameters representing the parameters of the lognormal distribution used for
#' the convolution and an optional scaling factor. This is akin to the model
#' used in [estimate_secondary()] and [simulate_secondary()].
#'
#' Up to version 1.4.0 this function was called [simulate_secondary()].
#'
#' @param data A `<data.frame>` containing the `date` of report and `primary`
#' cases as a numeric vector.
#'
#' @param family Character string defining the observation model. Options are
#' Negative binomial ("negbin"), the default, Poisson ("poisson"), and "none"
#' meaning the expectation is returned.
#'
#' @param delay_max Integer, defaulting to 30 days. The maximum delay used in
#' the convolution model.
#'
#' @param ... Additional parameters to pass to the observation model (i.e
#'  `rnbinom` or `rpois`).
#'
#' @return A `<data.frame>` containing simulated data in the format required by
#' [estimate_secondary()].
#'
#' @seealso [estimate_secondary()]
#' @inheritParams secondary_opts
#' @importFrom data.table as.data.table copy shift
#' @importFrom purrr pmap_dbl
#' @importFrom rlang arg_match
#' @export
#' @examples
#' # load data.table for manipulation
#' library(data.table)
#'
#' #### Incidence data example ####
#'
#' # make some example secondary incidence data
#' cases <- example_confirmed
#' cases <- as.data.table(cases)[, primary := confirm]
#'
#' # Assume that only 40 percent of cases are reported
#' cases[, scaling := 0.4]
#'
#' # Parameters of the assumed log normal delay distribution
#' cases[, meanlog := 1.8][, sdlog := 0.5]
#'
#' # Simulate secondary cases
#' cases <- convolve_and_scale(cases, type = "incidence")
#' cases
#' #### Prevalence data example ####
#'
#' # make some example prevalence data
#' cases <- example_confirmed
#' cases <- as.data.table(cases)[, primary := confirm]
#'
#' # Assume that only 30 percent of cases are reported
#' cases[, scaling := 0.3]
#'
#' # Parameters of the assumed log normal delay distribution
#' cases[, meanlog := 1.6][, sdlog := 0.8]
#'
#' # Simulate secondary cases
#' cases <- convolve_and_scale(cases, type = "prevalence")
#' cases
convolve_and_scale <- function(data, type = c("incidence", "prevalence"),
                               family = c("none", "poisson", "negbin"),
                               delay_max = 30, ...) {
  type <- arg_match(type)
  family <- arg_match(family)
  data <- as.data.table(data)
  data <- copy(data)
  data <- data[, index := seq_len(.N)]
  # apply scaling
  data <- data[, scaled := scaling * primary]
  # add convolution
  data <- data[
    ,
    conv := pmap_dbl(
      list(i = index, m = meanlog, s = sdlog),
      function(i, m, s) {
        discretised_lognormal_pmf_conv(
          scaled[max(1, i - delay_max - 1):i],
          meanlog = m, sdlog = s
        )
      }
    )
  ]
  # build model
  if (type == "incidence") {
    data <- data[, secondary := conv]
  } else if (type == "prevalence") {
    data <- data[1, secondary := scaled]
    for (i in 2:nrow(data)) {
      index <-
        data[c(i - 1, i)][, secondary := shift(secondary, 1) - conv]
      index <- index[secondary < 0, secondary := 0]
      data[i, ] <- index[2][, secondary := secondary + scaled]
    }
  }
  # check secondary is greater that zero
  data <- data[secondary < 0, secondary := 0]
  data <- data[!is.na(secondary)]
  # apply observation model
  if (family == "poisson") {
    data <- data[, secondary := map_dbl(secondary, ~ rpois(1, .))]
  } else if (family == "negbin") {
    data <- data[, secondary := map_dbl(
      secondary, ~ rnbinom(1, mu = .), ...
    )]
  }
  data <- data[, secondary := as.integer(secondary)]
  data[]
}

#' Forecast Secondary Observations Given a Fit from estimate_secondary
#'
#' @description
#' This function forecasts secondary observations using the delay and scaling
#' parameters estimated by [estimate_secondary()] and a primary observation
#' for the forecast horizon. The primary observation (the `primary` argument)
#' can be supplied as one of:
#'
#' - a `<data.frame>` of primary values by `date` (column `value`), for
#'   example observed primary data. Without a `sample` column the same primary
#'   values are used for each sample of the secondary forecast.
#' - a `<data.frame>` of primary values by `date` and `sample`, for example
#'   samples from a forecast of the primary observation, so that uncertainty
#'   in the primary observation is carried into the secondary forecast.
#' - an `<estimate_infections>` object as produced by [estimate_infections()],
#'   in which case samples of `primary_variable` after the last date of the
#'   [estimate_secondary()] fit are used.
#'
#' To simulate a secondary observation from fixed delay and scaling
#' parameters rather than from a fit, use [simulate_secondary()]. See
#' `vignette("forecasting_multiple_data_streams", package = "EpiNow2")` for a
#' worked example forecasting a secondary observation from a forecast made
#' with [estimate_infections()].
#'
#' @param estimate An object of class "estimate_secondary" as produced by
#' [estimate_secondary()].
#'
#' @param primary A `<data.frame>` containing at least `date` and `value`
#' (integer) variables and optionally `sample`. Used as the primary observation
#' used to forecast the secondary observations. Alternatively, this may be an
#' object of class "estimate_infections" as produced by `estimate_infections()`.
#' If `primary` is of class "estimate_infections" then the internal samples will
#' be filtered to have a minimum date ahead of those observed in the `estimate`
#' object.
#'
#' @param primary_variable A character string indicating the primary variable,
#' defaulting to "reported_cases". Only used when primary is of class
#' `<estimate_infections>`.
#'
#' @param model A compiled stan model as returned by [rstan::stan_model()].
#'
#' @param samples Numeric, number of posterior samples to simulate from. The
#' default is to use all samples in the `primary` input when present. If not
#' present the default is to use 1000 samples.
#'
#' @param all_dates Logical, defaults to FALSE. Should a forecast for all dates
#' and not just those in the forecast horizon be returned.
#'
#' @return A list containing: `predictions` (a `<data.frame>` ordered by date
#' with the primary, and secondary observations, and a summary of the forecast
#' secondary observations. For primary observations in the forecast horizon
#' when uncertainty is present the median is used), `samples` a `<data.frame>`
#' of forecast secondary observation posterior samples, and `forecast` a summary
#' of the forecast secondary observation posterior.
#'
#' @importFrom rstan extract sampling
#' @importFrom data.table rbindlist merge.data.table as.data.table setorderv
#' @importFrom data.table setcolorder copy
#' @importFrom lubridate days wday
#' @importFrom utils tail
#' @importFrom purrr map
#' @inheritParams estimate_secondary
#' @inheritParams stan_opts
#' @seealso [estimate_secondary()] [simulate_secondary()]
#' @export
#' @examples
#' \donttest{
#' # set number of cores to use
#' old_opts <- options()
#' options(mc.cores = ifelse(interactive(), 4, 1))
#'
#' # load data.table for manipulation
#' library(data.table)
#'
#' # make some example secondary incidence data
#' cases <- example_confirmed
#' cases <- as.data.table(cases)[, primary := confirm]
#' # Assume that only 40 percent of cases are reported
#' cases[, scaling := 0.4]
#' # Parameters of the assumed log normal delay distribution
#' cases[, meanlog := 1.8][, sdlog := 0.5]
#'
#' # Simulate secondary cases
#' cases <- convolve_and_scale(cases, type = "incidence")
#'
#' # fit model to the first 60 days of example data
#' est <- estimate_secondary(cases[1:60],
#'   obs = obs_opts(scale = Normal(mean = 0.2, sd = 0.2), week_effect = FALSE)
#' )
#'
#' #### Forecast from observed primary values ####
#'
#' primary <- cases[seq(61, .N), .(date, value = primary)]
#' preds <- forecast_secondary(est, primary)
#' plot(preds, new_obs = cases, from = "2020-05-01")
#'
#' #### Forecast from samples of primary values ####
#'
#' # here 100 samples are drawn around the observed primary values; in
#' # practice these would usually be samples from a forecast of the primary
#' primary_samples <- primary[, .(sample = 1:100), by = c("date", "value")]
#' primary_samples[, value := rpois(.N, value)]
#' sample_preds <- forecast_secondary(est, primary_samples)
#' plot(sample_preds, new_obs = cases, from = "2020-05-01")
#'
#' #### Forecast from an estimate_infections() fit ####
#'
#' # estimate the primary observation over the fitted period and forecast it
#' # samples and calculation time have been reduced for this example
#' inf <- estimate_infections(cases[1:60, .(date, confirm = primary)],
#'   generation_time = gt_opts(example_generation_time),
#'   delays = delay_opts(example_incubation_period + example_reporting_delay),
#'   rt = rt_opts(prior = LogNormal(mean = 2, sd = 0.1)),
#'   stan = stan_opts(samples = 100, warmup = 200)
#' )
#' inf_preds <- forecast_secondary(est, inf)
#' plot(inf_preds, new_obs = cases, from = "2020-05-01")
#'
#' options(old_opts)
#' }
forecast_secondary <- function(estimate,
                               primary,
                               primary_variable = "reported_cases",
                               model = NULL,
                               backend = "rstan",
                               samples = NULL,
                               all_dates = FALSE,
                               CrIs = c(0.2, 0.5, 0.9)) {
  ## deal with input if data frame
  if (inherits(primary, "data.frame")) {
    primary <- as.data.table(primary)
    if (is.null(primary$sample)) {
      if (is.null(samples)) {
        samples <- 1000
      }
      primary <- primary[, .(date, sample = list(1:samples), value)]
      primary <- primary[,
        .(sample = as.numeric(unlist(sample))),
        by = c("date", "value")
      ]
    }
    primary <- primary[, .(date, sample, value)]
  }
  if (inherits(primary, "estimate_infections")) {
    primary_samples <- get_samples(primary)
    primary <- primary_samples[variable == primary_variable]
    primary <- primary[date > max(get_predictions(estimate)$date, na.rm = TRUE)]
    primary <- primary[, .(date, sample, value)]
    if (!is.null(samples)) {
      primary <- primary[sample(.N, samples, replace = TRUE)]
    }
  }
  ## rename to avoid conflict with estimate
  updated_primary <- primary

  ## extract samples from given stanfit object
  draws <- extract_stan_samples(estimate$fit,
    pars = c(
      "sim_secondary", "log_lik",
      "lp__", "secondary"
    ),
    include = FALSE
  )
  # day_of_week_simplex is dropped from the fit when the weekly effect is off;
  # supply the flat simplex the simulation model requires.
  if (estimate$args$week_effect == 1) {
    n_samples <- max(vapply(draws, NROW, integer(1)))
    draws$day_of_week_simplex <- matrix(1, nrow = n_samples, ncol = 1)
  }

  # extract data from stanfit
  stan_data <- estimate$args

  # combined primary from data and input primary
  predictions <- get_predictions(estimate)
  predictions <- merge(
    predictions, estimate$observations, by = "date", all = TRUE
  )
  primary_fit <- predictions[
    ,
    .(date, value = primary, sample = list(unique(updated_primary$sample)))
  ]
  primary_fit <- primary_fit[date <= min(primary$date, na.rm = TRUE)]
  primary_fit <- primary_fit[,
    .(sample = as.numeric(unlist(sample))),
    by = c("date", "value")
  ]
  primary_fit <- rbindlist(
    list(primary_fit, updated_primary),
    use.names = TRUE
  )
  setorderv(primary_fit, c("sample", "date"))

  # update data with primary samples and day of week
  stan_data$primary <- t(
    matrix(primary_fit$value, ncol = length(unique(primary_fit$sample)))
  )
  stan_data$day_of_week <- add_day_of_week(
    unique(primary_fit$date), stan_data$week_effect
  )
  stan_data$n <- nrow(stan_data$primary)
  stan_data$t <- ncol(stan_data$primary)
  stan_data$horizon <- nrow(primary[sample == min(sample)])

  # extract samples for posterior of estimates
  posterior_samples <- sample(stan_data$n, stan_data$n, replace = TRUE)
  draws <- map(draws, function(x) as.matrix(x[posterior_samples, ]))
  # combine with data
  stan_data <- c(stan_data, draws)

  # allocate empty parameters
  stan_data <- allocate_empty(
    stan_data, c("params", "delay_params"),
    n = stan_data$n
  )
  stan_data$all_dates <- as.integer(all_dates)

  ## simulate
  stan_args <- create_stan_args(
    stan_opts(
      model = model, backend = backend, chains = 1, samples = 1, warmup = 1
    ),
    data = stan_data, fixed_param = TRUE, model = "simulate_secondary"
  )

  sims <- fit_model(stan_args, id = "simulate_secondary")

  # extract samples and organise
  dates <- unique(primary_fit$date)
  samples <- extract_stan_samples(sims, "sim_secondary")$sim_secondary
  samples <- as.data.table(samples)
  colnames(samples) <- c("iterations", "sample", "time", "value")
  samples <- samples[, c("iterations", "time") := NULL]
  samples <- samples[
    ,
    date := rep(
      tail(dates, ifelse(all_dates, stan_data$t, stan_data$horizon)),
      stan_data$n
    )
  ]

  # summarise samples
  summarised <- calc_summary_measures(samples,
    summarise_by = "date",
    CrIs = CrIs
  )
  summarised <- summarised[, map(.SD, round, digits = 1)]

  # construct output
  out <- list()
  out$samples <- samples
  out$forecast <- summarised
  # link previous prediction observations with forecast observations
  preds_with_obs <- merge(
    get_predictions(estimate), estimate$observations, by = "date"
  )
  forecast_obs <- rbindlist(
    list(
      preds_with_obs[, .(date, primary, secondary)],
      copy(primary)[, .(primary = median(value)), by = "date"]
    ),
    use.names = TRUE, fill = TRUE
  )
  setorderv(forecast_obs, "date")
  # add in predictions in estimate_secondary format
  out$predictions <- merge.data.table(summarised,
    forecast_obs,
    by = "date", all = TRUE
  )
  setcolorder(
    out$predictions, c("date", "primary", "secondary", "mean", "sd")
  )
  # Store observations for compatibility with estimate_secondary methods
  out$observations <- forecast_obs[, .(date, primary, secondary)]
  class(out) <- c("forecast_secondary", class(out))
  out
}
