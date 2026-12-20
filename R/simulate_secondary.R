#' Simulate secondary observations from primary observations
#'
#' Simulations are done from a given trajectory of primary observations by
#' applying any given delays and observation parameters.
#'
#' In order to simulate, all parameters that are specified such as the mean and
#' standard deviation of delays or observation scaling, must be fixed.
#' Uncertain parameters are not allowed.
#'
#' This uses the same model as [estimate_secondary()] and
#' [forecast_secondary()], but with fixed rather than estimated parameters, so
#' no model fit is required. [forecast_secondary()] instead uses the
#' parameters estimated by [estimate_secondary()]. Passing a primary
#' trajectory that extends past the observed period (for example a forecast or
#' a scenario of the primary observation) gives a projection of the secondary
#' observation over that period.
#'
#' A function of the same name that was previously based on a reimplementation
#' of that model in R with potentially time-varying scalings and delays is
#' available as `convolve_and_scale()`.
#' @param primary a data frame of primary reports (column `primary`) by date
#'   (column `date`). Column `primary` must be numeric and `date` must be in
#'   date format.
#' @inheritParams simulate_infections
#' @inheritParams estimate_secondary
#' @importFrom checkmate assert_numeric
#' @importFrom cli cli_abort
#' @return A data.table of simulated secondary observations (column `secondary`)
#'   by date.
#' @seealso [estimate_secondary()] [forecast_secondary()]
#'   [convolve_and_scale()]
#' @export
#' @examples
#' \donttest{
#' ## load data.table to manipulate `example_confirmed` below
#' library(data.table)
#' cases <- as.data.table(example_confirmed)[, primary := confirm]
#' sim <- simulate_secondary(
#'   cases,
#'   delays = delay_opts(fix_parameters(example_reporting_delay)),
#'   obs = obs_opts(family = "poisson")
#' )
#'
#' ## project secondary observations beyond the observed period, here
#' ## assuming primary observations stay at their last observed value for
#' ## two weeks
#' future <- data.table(
#'   date = max(cases$date) + 1:14,
#'   primary = cases[.N, primary]
#' )
#' projection <- simulate_secondary(
#'   rbind(cases[, .(date, primary)], future),
#'   delays = delay_opts(fix_parameters(example_reporting_delay)),
#'   obs = obs_opts(family = "poisson")
#' )
#' projection[date > max(cases$date)]
#' }
simulate_secondary <- function(primary,
                               day_of_week_effect = NULL,
                               secondary = secondary_opts(),
                               delays = delay_opts(),
                               truncation = trunc_opts(),
                               obs = obs_opts(),
                               CrIs = c(0.2, 0.5, 0.9),
                               backend = "rstan") {
  check_simulation_input(primary, "primary")
  assert_numeric(day_of_week_effect, lower = 0, null.ok = TRUE)
  assert_class(secondary, "secondary_opts")
  assert_class(delays, "delay_opts")
  assert_class(truncation, "trunc_opts")
  assert_class(obs, "obs_opts")

  ## create primary values for all dates modelled
  all_dates <- data.table(
    date = seq.Date(min(primary$date), max(primary$date), by = "day")
  )
  primary <- merge.data.table(all_dates, primary, by = "date", all.x = TRUE)
  primary <- primary[, primary := nafill(primary, type = "const", fill = 0)]

  stan_data <- list(
    n = 1,
    t = nrow(primary),
    horizon = nrow(primary),
    all_dates = 0,
    obs = array(integer(0)),
    primary = array(primary$primary, dim = c(1, nrow(primary))),
    seeding_time = 0L
  )

  stan_data <- c(stan_data, secondary)

  stan_data <- c(stan_data, create_stan_delays(
    reporting = delays,
    truncation = truncation
  ))

  if (length(stan_data$delay_params_sd) > 0 &&
        any(stan_data$delay_params_sd > 0)) {
    cli_abort(
      c(
        "!" = "Cannot simulate from uncertain parameters.",
        "i" = "Use {.fn fix_parameters} to set the parameters of uncertain
        distributions either using the mean or a randomly sampled value."
      )
    )
  }
  if (stan_data$delay_n_np_est > 0) {
    cli_abort(
      c(
        "!" = "Cannot simulate from estimated nonparametric delays.",
        "i" = "Use {.fn fix_parameters} to resolve the Dirichlet prior to a
        fixed PMF using either the prior mean or a randomly sampled PMF."
      )
    )
  }
  stan_data$delay_params <- array(
    stan_data$delay_params_mean,
    dim = c(1, length(stan_data$delay_params_mean))
  )
  stan_data$delay_params_sd <- NULL

  stan_data <- c(stan_data, create_obs_model(
    obs,
    dates = primary$date
  ))

  if (get_distribution(obs$scale) != "fixed") {
    cli_abort(
      c(
        "!" = "Cannot simulate from uncertain observation scaling.",
        "i" = "Use fixed scaling instead."
      )
    )
  }

  if (!is.null(obs$dispersion) &&
        get_distribution(obs$dispersion) != "fixed") {
    cli_abort(
      c(
        "!" = "Cannot simulate from uncertain overdispersion.",
        "i" = "Use fixed overdispersion instead."
      )
    )
  }

  params <- list(
    make_param("fraction_observed", obs$scale, lower_bound = 0),
    make_param("reporting_overdispersion", obs$dispersion, lower_bound = 0)
  )

  stan_data <- c(stan_data, create_stan_params(params))

  ## set empty params matrix - variable parameters not supported here
  stan_data$params <- array(dim = c(1, 0))

  ## day of week effect
  check_day_of_week_effect(day_of_week_effect, stan_data$week_effect)
  if (is.null(day_of_week_effect)) {
    day_of_week_effect <- rep(1, stan_data$week_effect)
  }

  day_of_week_effect <- day_of_week_effect / sum(day_of_week_effect)
  stan_data$day_of_week_simplex <- array(
    day_of_week_effect,
    dim = c(1, stan_data$week_effect)
  )

  # Create stan arguments
  stan <- stan_opts(backend = backend, chains = 1, samples = 1, warmup = 1)
  stan_args <- create_stan_args(
    stan,
    data = stan_data, fixed_param = TRUE, model = "simulate_secondary",
    verbose = FALSE
  )

  ## simulate
  sim <- fit_model(stan_args, id = "simulate_secondary")

  secondary <- extract_stan_samples(sim, "sim_secondary")$sim_secondary[1, , ]
  out <- data.table(date = all_dates$date, secondary = secondary)

  out[]
}
