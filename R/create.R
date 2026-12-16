#' Get accumulation flags from data
#'
#' @description Returns the `accumulate` column if present, otherwise
#'   a vector of `FALSE` (no accumulation).
#' @param data A data.table that may contain an `accumulate` column.
#' @return A logical vector of length `nrow(data)`.
#' @keywords internal
get_accumulate <- function(data) {
  if ("accumulate" %in% colnames(data)) {
    data$accumulate
  } else {
    rep(FALSE, nrow(data))
  }
}

#' Create Delay Shifted Cases
#'
#'
#' This functions creates a data frame of reported cases that has been smoothed
#' using a centred partial rolling average (with a period set by
#' `smoothing_window`) and shifted back in time by some delay. It is used by
#' [estimate_infections()] to generate the mean shifted prior on which the back
#' calculation method (see [backcalc_opts()]) is based.
#'
#' @details
#' The function first shifts all the data back in time by `shift` days (thus
#' discarding the first `shift` days of data) and then applies a centred
#' rolling mean of length `smoothing_window` to the shifted data except for
#' the final period. The final period (the forecast horizon plus half the
#' smoothing window) is instead replaced by a log-linear model fit (with 1
#' added to the data for fitting to avoid zeroes and later subtracted again),
#' projected to the end of the forecast horizon. The initial part of the data
#' (corresponding to the length of the smoothing window) is then removed, and
#' any non-integer resulting values rounded up.
#'
#' @param smoothing_window Numeric, the rolling average smoothing window
#' to apply. Must be odd in order to be defined as a centred average.
#'
#' @param shift Numeric, mean delay shift to apply.
#'
#' @inheritParams estimate_infections
#' @inheritParams create_stan_data
#' @importFrom data.table copy shift frollmean fifelse .N
#' @importFrom stats lm
#' @importFrom runner mean_run
#' @return A `<data.frame>` for shifted reported cases
#' @keywords internal
#' @examples
#' \dontrun{
#' shift <- 7
#' horizon <- 7
#' smoothing_window <- 14
#' ## add NAs for horizon
#' cases <- add_horizon(example_confirmed[1:30], horizon)
#' ## add zeroes initially
#' cases <- data.table::rbindlist(list(
#'   data.table::data.table(
#'     date = seq(
#'       min(cases$date) - 10,
#'       min(cases$date) - 1,
#'       by = "days"
#'     ),
#'     confirm = 0, breakpoint = 0
#'   ),
#'   cases
#' ))
#' create_shifted_cases(cases, shift, smoothing_window, horizon)
#' }
create_shifted_cases <- function(data, shift,
                                 smoothing_window, horizon) {
  shifted_reported_cases <- copy(data)
  ## turn initial NAs into zeroes
  shifted_reported_cases[cumsum(!is.na(confirm)) == 0L, confirm := 0.0]
  ## pad with additional zeroes
  shifted_reported_cases <- pad_reported_cases(
    shifted_reported_cases, smoothing_window, 0.0
  )

  if ("accumulate" %in% colnames(data)) {
    shifted_reported_cases[
      is.na(confirm) & accumulate,
      confirm := 0
    ]
  }
  shifted_reported_cases[
    ,
    confirm := shift(confirm,
      n = shift,
      type = "lead", fill = NA
    )
  ][
    ,
    confirm := mean_run(
      confirm,
      k = smoothing_window, lag = -floor(smoothing_window / 2)
    )
  ]

  ## Forecast trend on reported cases using the last week of data
  final_period <- shifted_reported_cases[!is.na(confirm)][
    max(1, .N - smoothing_window):.N
  ][
    ,
    t := seq_len(.N)
  ]
  lm_model <- lm(log(confirm + 1) ~ t, data = final_period)
  ## Estimate unreported future infections using a log linear model
  shifted_reported_cases <- shifted_reported_cases[
    date >= min(final_period$date), t := seq_len(.N)
  ][
    ,
    confirm := fifelse(
      !is.na(t) & t >= 0,
      exp(lm_model$coefficients[1] + lm_model$coefficients[2] * t) - 1,
      confirm
    )
  ][, t := NULL]

  ## Drop median generation interval initial values
  shifted_reported_cases <- shifted_reported_cases[
    ,
    confirm := ceiling(confirm)
  ]
  shifted_reported_cases <- shifted_reported_cases[-(1:smoothing_window)]
  if (anyNA(shifted_reported_cases$confirm)) {
    cli_abort(
      c(
        "!" = "Some values are missing after prior smoothing. Consider
        increasing the smoothing using the {.var prior_window} argument in
        {.fn backcalc_opts}."
      )
    )
  }
  shifted_reported_cases
}

#' Construct the Required Future Rt assumption
#'
#' @description
#' Converts the `future` argument from [rt_opts()] into arguments that can be
#' passed to stan.
#'
#' @param future A character string or integer. This argument indicates how to
#' set future Rt values. Supported options are to project using the Rt model
#' ("project"), to use the latest estimate based on partial data ("latest"),
#' to use the latest estimate based on data that is over 50% complete
#' ("estimate"). If an integer is supplied then the Rt estimate from this many
#' days into the future (or past if negative) past will be used forwards in
#' time.
#'
#' @param delay Numeric mean delay
#' @importFrom rlang arg_match
#' @keywords internal
#' @return A list containing a logical called fixed and an integer called from
create_future_rt <- function(future = c("latest", "project", "estimate"),
                             delay = 0) {
  out <- list(fixed = FALSE, from = 0)
  if (is.character(future)) {
    future <- arg_match(future)
    if (future != "project") {
      out$fixed <- TRUE
      out$from <- ifelse(future == "latest", 0, -delay)
    }
  } else if (is.numeric(future)) {
    out$fixed <- TRUE
    out$from <- as.integer(future)
  }
  out
}

#' Create Time-varying Reproduction Number Data
#'
#' @description
#' Takes the output from [rt_opts()] and converts it into a list understood by
#' stan.
#'
#' @param rt A list of options as generated by [rt_opts()] defining Rt
#' estimation. Defaults to [rt_opts()]. To generate new infections using
#' the non-mechanistic model instead of the renewal equation model, use
#' `rt = NULL`. The non-mechanistic model internally uses the setting
#' `rt = rt_opts(use_rt = FALSE, future = "project", gp_on = "R0")`.
#'
#' @param horizon Numeric, forecast horizon.
#'
#' @param data A `data.table` of case data (optional). Used for validation
#' checks.
#'
#' @importFrom cli cli_abort cli_warn
#'
#' @seealso [rt_opts()]
#' @return A list of settings defining the time-varying reproduction number
#' @inheritParams create_future_rt
#' @keywords internal
#' @examples
#' \dontrun{
#' # default Rt data
#' create_rt_data()
#'
#' # settings when no Rt is desired
#' create_rt_data(rt = NULL)
#' }
create_rt_data <- function(rt = rt_opts(), delay = 0, horizon = 0,
                           data = NULL) {
  # Define if GP is on or off
  if (is.null(rt)) {
    rt <- rt_opts(
      use_rt = FALSE,
      future = "project",
      gp_on = "R0",
      rw = 0
    )
  }
  # define future Rt arguments
  future_rt <- create_future_rt(
    future = rt$future,
    delay = delay
  )

  # Get pop_floor value
  pop_floor_value <- rt$pop_floor

  # Warn if fixed population is smaller than cumulative cases
  if (rt$pop != Fixed(0) && !is.null(data) &&
        get_distribution(rt$pop) == "fixed") {
    pop_value <- mean(rt$pop, ignore_uncertainty = TRUE)
    total_cases <- sum(data[!is.na(confirm)]$confirm, na.rm = TRUE)

    if (pop_value < total_cases) {
      # nolint start: duplicate_argument_linter
      cli_warn(
        c(
          "!" = "Population ({pop_value}) is smaller than cumulative cases",
          "!" = "({total_cases}).",
          "i" = "This suggests the population value is incorrect.",
          "i" = "Consider using the total at-risk population, not a subset."
        )
      )
      # nolint end
    }
  }

  # map settings to underlying gp stan requirements
  rt_data <- list(
    estimate_r = as.numeric(rt$use_rt),
    use_pop =
      as.integer(rt$pop != Fixed(0)) + as.integer(rt$pop_period == "all"),
    pop_floor = pop_floor_value,
    future_time = horizon - future_rt$from,
    growth_method = list(
      "infections" = 0, "infectiousness" = 1
    )[[rt$growth_method]]
  )
  rt_data
}

#' Build the time-varying state of the reproduction number
#'
#' The prior of [rt_opts()] applies to the initial Rt. A Gaussian process acts
#' on log Rt (`gp_on = "R0"`) or on its first differences (`gp_on = "R_t-1"`).
#' A random walk steps every `rw` days or, if `rw` is 0, at the breakpoints.
#'
#' @param rt An `<rt_opts>` object.
#' @param gp A `<gp_opts>` object, or `NULL` for no Gaussian process.
#' @param breakpoints The `breakpoint` column over the observed and forecast
#'   window after seeding, or `NULL`.
#' @return The internal state specification of Rt, or the prior of `rt` when
#'   Rt does not vary over time.
#' @keywords internal
rt_state_spec <- function(rt, gp, breakpoints) {
  components <- list()
  if (!is.null(gp)) {
    components <- list(gp_component(gp, diff = rt$gp_on != "R0"))
  }
  rw_knots <- NULL
  if (rt$rw > 0) {
    rw_knots <- seq_len(length(breakpoints) %/% rt$rw) * rt$rw
  } else if (rt$use_breakpoints) {
    rw_knots <- which(breakpoints == 1)
  }
  if (length(rw_knots) > 0) {
    components <- c(components, list(rw_component(rw_knots)))
  }
  if (length(components) == 0) {
    return(rt$prior)
  }
  new_state(
    rt$prior, prior_on = "initial", components = components,
    future = rt$future
  )
}

#' Build the time-varying state of latent infections for back-calculation
#'
#' @param gp A `<gp_opts>` object, or `NULL` for no Gaussian process.
#' @return A state for the log scaling of the shifted reported cases: a
#'   Gaussian process around zero over the whole time series and horizon, or
#'   `NULL` when `gp` is `NULL`.
#' @keywords internal
backcalc_state_spec <- function(gp) {
  if (is.null(gp)) {
    return(NULL)
  }
  new_state(
    Fixed(0), prior_on = "mean", link = "identity",
    components = list(gp_component(gp, diff = FALSE)), future = "project"
  )
}

#' Create Back Calculation Data
#'
#' @description
#' Takes the output of [backcalc_opts()] and converts it into a list understood
#' by stan.
#'
#' @param backcalc A list of options as generated by [backcalc_opts()] to
#' define the back calculation. Defaults to [backcalc_opts()].
#'
#' @seealso [backcalc_opts()]
#' @importFrom data.table fcase
#' @return A list of settings defining the Gaussian process
#' @keywords internal
create_backcalc_data <- function(backcalc = backcalc_opts()) {
  list(
    rt_half_window = as.integer((backcalc$rt_window - 1) / 2),
    backcalc_prior = fcase(
      backcalc$prior == "none", 0,
      backcalc$prior == "reports", 1,
      backcalc$prior == "infections", 2,
      default = 0
    )
  )
}

#' Number of time points modelled by the Gaussian process
#'
#' @description
#' A Gaussian process on first differences has one point fewer than its free
#' window.
#'
#' @inheritParams gp_ls_range
#' @return An integer giving the number of time points.
#' @keywords internal
gp_noise_terms <- function(stan_data) {
  stan_data$gp_n_free - stan_data$gp_diff
}

#' Half-range of the Gaussian process time points
#'
#' @param n Length of the Gaussian process.
#' @return The half-range (in days) of `n` equally spaced daily time points,
#'   with a minimum of 0.5.
#' @keywords internal
gp_half_range <- function(n) {
  max(n - 1, 1) / 2
}

#' Constants linking the lengthscale to the approximate GP settings
#'
#' @description
#' Constants from Riutort-Mayol et al. (2023, Section 4.3.1)
#' \doi{10.1007/s11222-022-10167-2}. With half-range `S`, boundary factor
#' `c` and `m` basis functions, lengthscales `l` are approximated accurately
#' when `m >= m_factor * c * S / l` and `c >= c_factor * l / S` (with
#' `c >= 1.2`). The paper does not cover Matern 1/2 (equivalently, the
#' Ornstein-Uhlenbeck kernel). Its `m_factor` is derived by repeating the
#' paper's simulation procedure (see the `hsgp_m_c_relationship` folder,
#' branch `matern-half-m-c-relationship`, of
#' \url{https://github.com/sbfnk-bot/basis_functions_approach_to_GP}).
#' The same procedure reproduced the squared exponential and Matern 3/2 and
#' 5/2 constants to within 8-13%. Matern 1/2 is the roughest kernel, so it
#' needs the most basis functions. Its `c_factor` was not independently
#' validated and uses the Matern 3/2 value. The periodic kernel has no
#' boundary and needs `m >= m_factor * S / l` basis functions (Appendix B), so
#' its `c_factor` is `NA`.
#'
#' @param gp_type Integer kernel type as used in the Stan model (0: squared
#'   exponential, 1: periodic, 2: Matern).
#' @param nu Numeric Matern order.
#' @return A list with elements `m_factor` and `c_factor`.
#' @keywords internal
gp_approx_constants <- function(gp_type, nu) {
  if (gp_type == 1) {
    return(list(m_factor = 3.72, c_factor = NA_real_))
  }
  if (gp_type == 0 || is.infinite(nu)) {
    list(m_factor = 1.75, c_factor = 3.2)
  } else if (nu == 5 / 2) {
    list(m_factor = 2.65, c_factor = 4.1)
  } else if (nu == 1 / 2) {
    list(m_factor = 8.6, c_factor = 4.5)
  } else {
    list(m_factor = 3.42, c_factor = 4.5)
  }
}

#' Quantiles of the lengthscale prior
#'
#' @description
#' Quantiles of a lengthscale prior truncated to be positive and below its
#' maximum.
#'
#' @param ls A `<dist_spec>` giving the lengthscale prior.
#' @param probs Numeric vector of probabilities.
#' @return A numeric vector of quantiles.
#' @importFrom stats quantile
#' @keywords internal
gp_ls_quantiles <- function(ls, probs = c(0.05, 0.95)) {
  check_gp_ls_prior(ls)
  p_lower <- cdf(ls, 0)
  unname(quantile(ls, p_lower + probs * (1 - p_lower)))
}

#' Choose the boundary factor and number of basis functions
#'
#' @description
#' Settings not given in [gp_opts()] are chosen from the lengthscale prior
#' using [gp_approx_constants()]. The boundary factor is set by the upper
#' (95%) prior quantile, as longer lengthscales need a wider boundary. The
#' number of basis functions is then set by the lower (5%) prior quantile, as
#' shorter lengthscales need more basis functions. The periodic kernel has no
#' boundary, so only the number of basis functions is chosen.
#'
#' @param gp A `<gp_opts>` object.
#' @param n Length of the Gaussian process.
#' @inheritParams gp_approx_constants
#' @return A list with the boundary factor `L` and number of basis functions
#'   `M`.
#' @importFrom rlang %||%
#' @keywords internal
gp_basis_settings <- function(gp, n, gp_type) {
  S <- gp_half_range(n)
  L <- gp$boundary_scale
  basis_prop <- gp$basis_prop
  constants <- gp_approx_constants(gp_type, gp$matern_order)
  periodic <- gp_type == 1
  if (periodic) {
    # not used by the periodic kernel
    L <- L %||% 1.5
  }
  if (is.null(L) || is.null(basis_prop)) {
    ls_quantiles <- gp_ls_quantiles(gp$ls)
  }
  if (is.null(L)) {
    L <- max(1.2, constants$c_factor * ls_quantiles[2] / S)
  }
  if (is.null(basis_prop)) {
    M <- ceiling(
      constants$m_factor * gp_boundary_factor(L, periodic) * S /
        ls_quantiles[1]
    )
  } else {
    M <- ceiling(n * basis_prop)
  }
  list(L = L, M = max(1, M))
}

#' Range of lengthscales the approximate GP represents accurately
#'
#' @param stan_data A list of Stan data as returned by [create_stan_data()],
#'   with one Gaussian process.
#' @return A numeric vector giving the shortest and longest lengthscale (in
#'   days) that the boundary factor and number of basis functions can
#'   approximate accurately. The longest is `Inf` for the periodic kernel,
#'   which has no boundary.
#' @keywords internal
gp_ls_range <- function(stan_data) {
  constants <- gp_approx_constants(stan_data$gp_kernel, stan_data$gp_nu)
  periodic <- stan_data$gp_kernel == 1
  L <- stan_data$gp_boundary_scale
  S <- gp_half_range(gp_noise_terms(stan_data))
  c(
    constants$m_factor * gp_boundary_factor(L, periodic) * S / stan_data$gp_M,
    if (periodic) Inf else L * S / constants$c_factor
  )
}

#' Boundary factor used when relating the lengthscale to the basis functions
#'
#' @param L Numeric boundary factor.
#' @param periodic Logical, whether the kernel is periodic. The periodic
#'   kernel has no boundary, so a factor of 1 is used.
#' @return A numeric boundary factor.
#' @keywords internal
gp_boundary_factor <- function(L, periodic) {
  if (periodic) 1 else L
}

#' Create Observation Model Settings
#'
#' @description
#' Takes the output of [obs_opts()] and converts it into a list understood
#' by stan.
#' @param obs A list of options as generated by [obs_opts()] defining the
#' observation model. Defaults to [obs_opts()].
#' @param dates A vector of dates used to calculate the day of the week.
#' @seealso [obs_opts()]
#' @return A list of settings ready to be passed to stan defining
#' the Observation Model
#' @keywords internal
#' @examples
#' \dontrun{
#' dates <- seq(as.Date("2020-03-15"), by = "days", length.out = 15)
#' # default observation model data
#' create_obs_model(dates = dates)
#'
#' # Poisson observation model
#' create_obs_model(obs_opts(family = "poisson"), dates = dates)
#'
#' # Applying a observation scaling to the data
#' create_obs_model(
#'   obs_opts(scale = Normal(mean = 0.4, sd = 0.01)),
#'   dates = dates
#' )
#'
#' # Apply a custom week week length
#' create_obs_model(obs_opts(week_length = 3), dates = dates)
#' }
create_obs_model <- function(obs = obs_opts(), dates) {
  opts <- list(
    model_type = as.numeric(obs$family == "negbin"),
    week_effect = ifelse(obs$week_effect, obs$week_length, 1),
    obs_weight = obs$weight,
    obs_scale = as.integer(obs$scale != Fixed(1)),
    likelihood = as.numeric(obs$likelihood),
    return_likelihood = as.numeric(obs$return_likelihood)
  )

  opts$day_of_week <- add_day_of_week(dates, opts$week_effect)

  opts
}

#' Create Stan Data Required for estimate_infections
#'
#' @description
#' Takes the output of [stan_opts()] and converts it into a list understood by
#' stan. Internally calls the other `create_` family of functions to
#' construct a single list for input into stan with all data required
#' present.
#'
#' @param seeding_time Integer; seeding time, usually obtained using
#' [get_seeding_time()].
#'
#' @inheritParams estimate_infections
#' @inheritParams create_obs_model
#' @inheritParams create_rt_data
#' @inheritParams create_backcalc_data
#' @inheritParams create_stan_params
#' @importFrom stats lm
#' @importFrom purrr safely
#' @return A list of stan data
#' @keywords internal
create_stan_data <- function(data, seeding_time, rt, obs, backcalc,
                             forecast, params) {
  cases <- data[(seeding_time + 1):.N]
  cases[, lookup := seq_len(.N)]
  case_times <- cases[!is.na(confirm), lookup]
  accumulate <- get_accumulate(cases)
  imputed_times <- cases[!accumulate, lookup]
  confirmed_cases <- cases[1:(.N - forecast$horizon)]$confirm
  if (is.null(rt)) {
    shifted_cases <- create_shifted_cases(
      data,
      shift = seeding_time,
      smoothing_window = backcalc$prior_window,
      horizon = forecast$horizon
    )
    shifted_confirmed_cases <- shifted_cases$confirm
  } else {
    shifted_confirmed_cases <- array(numeric(0))
  }


  stan_data <- list(
    cases = confirmed_cases[!is.na(confirmed_cases)],
    any_accumulate = as.integer(any(accumulate)),
    case_times = as.integer(case_times),
    imputed_times = as.integer(imputed_times),
    accumulate = as.integer(accumulate),
    lt = length(case_times),
    it = length(imputed_times),
    t = length(data$date),
    shifted_cases = shifted_confirmed_cases,
    burn_in = 0,
    seeding_time = seeding_time,
    horizon = forecast$horizon
  )
  # add Rt data
  stan_data <- c(
    stan_data,
    create_rt_data(rt,
      delay = stan_data$seeding_time, horizon = stan_data$horizon,
      data = data
    )
  )
  # backcalculation settings
  stan_data <- c(stan_data, create_backcalc_data(backcalc))

  # observation model data
  stan_data <- c(
    stan_data,
    create_obs_model(obs, dates = cases$date)
  )

  # parameters
  stan_data <- c(
    stan_data,
    create_stan_params(
      params,
      seeding_time = seeding_time, t = stan_data$t, horizon = stan_data$horizon
    )
  )

  # rescale mean shifted prior for back calculation if observation scaling is
  # used
  stan_data$shifted_cases <-
    stan_data$shifted_cases / mean(obs$scale)
  stan_data
}

##' Create initial conditions for delays
##'
##' @details
##' The nonparametric raw vector is seeded from its Dirichlet prior so chains
##' start near the configured mean rather than from generic random values.
##'
##' @inheritParams create_initial_conditions
##' @return A list of initial conditions for delays
##' @importFrom stats rgamma
##' @keywords internal
create_delay_inits <- function(stan_data) {
  out <- list()
  if (stan_data$delay_n_p > 0) {
    out$delay_params <- array(rtruncnorm(
      n = stan_data$delay_params_length, a = stan_data$delay_params_lower,
      mean = stan_data$delay_params_mean, sd = stan_data$delay_params_sd * 0.1
    ))
  } else {
    out$delay_params <- array(numeric(0))
  }
  # seed the gamma-trick raw vector near the Dirichlet prior mean
  if (isTRUE(stan_data$delay_np_est_length > 0)) {
    out$delay_np_est_raw <- array(rgamma(
      n = stan_data$delay_np_est_length,
      shape = stan_data$delay_np_est_alpha,
      rate = 1
    ))
  } else {
    out$delay_np_est_raw <- array(numeric(0))
  }
  out
}

#' Create Initial Conditions Generating Function
#' @description
#' Uses the output of [create_stan_data()] to create a function which can be
#' used to sample from the prior distributions (or as close as possible) for
#' parameters. Used in order to initialise each stan chain within a range of
#' plausible values.
#' @details
#' Each parameter, including the level and hyperparameters of a time-varying
#' state, is initialised from its prior. Infection model fields (`estimate_r`
#' and `week_effect`) are absent in the secondary and truncation models, and
#' their components are then initialised as empty.
#' @param stan_data A list of data as produced by [create_stan_data()].
#' @inheritParams create_stan_params
#' @return An initial condition generating function
#' @importFrom purrr map2_dbl transpose
#' @importFrom truncnorm rtruncnorm
#' @importFrom stats rnorm
#' @importFrom data.table fcase
#' @keywords internal
create_initial_conditions <- function(stan_data, params) {
  function() {
    out <- create_delay_inits(stan_data)

    if (isTRUE(stan_data$estimate_r == 1)) {
      out$initial_infections <- array(rnorm(1))
    } else {
      out$initial_infections <- array(numeric(0))
    }
    out$state_rw_steps <- array(rnorm(stan_data$n_rw_knots %||% 0, 0, 0.1))
    # the periodic kernel has two coefficients per basis function
    n_gp_eta <- sum(stan_data$gp_M * (1 + (stan_data$gp_kernel == 1)))
    out$state_gp_eta <- array(rnorm(n_gp_eta, 0, 0.1))

    if (isTRUE(stan_data$week_effect > 0)) {
      out$day_of_week_simplex <- array(
        rep(1 / stan_data$week_effect, stan_data$week_effect)
      )
    }
    # match the parameter order of create_stan_params()
    params <- Filter(function(p) !is.null(p$dist), params)
    params <- create_state_data(
      params, stan_data$seeding_time, stan_data$t, stan_data$horizon
    )$params
    tparams <- transpose(params)
    null <- vapply(tparams$dist, is.null, logical(1))
    fixed <- vapply(
      tparams$dist[!null], get_distribution, character(1)
    ) == "fixed"
    param_means <- vapply(
      tparams$dist[!null][!fixed],
      mean,
      ignore_uncertainty = FALSE,
      FUN.VALUE = numeric(1)
    )
    param_sds <- vapply(
      tparams$dist[!null][!fixed],
      sd,
      ignore_uncertainty = FALSE,
      FUN.VALUE = numeric(1)
    )
    if (stan_data$n_params_variable > 0) {
      draws <- rtruncnorm(
        stan_data$n_params_variable,
        a = stan_data$params_lower, b = stan_data$params_upper,
        mean = param_means, sd = param_sds
      )
      # levels with their prior on the initial value are unbounded above
      upper <- ifelse(
        stan_data$params_skip_state_init_prior %||% 0 == 1,
        Inf, stan_data$params_upper
      )
      out$params_raw <- array((params_link(
        draws, stan_data$params_lower, upper
      ) - stan_data$params_loc) / stan_data$params_scale)
    } else {
      out$params_raw <- array(numeric(0))
    }
    out
  }
}

#' Initialise Sampling Using the Pathfinder Algorithm
#'
#' @description
#' Returns `init` unchanged unless `init_method` is "pathfinder" and sampling
#' (rather than fixed-parameter sampling or an approximate method) is being
#' used. In that case it returns the estimate of the posterior from the
#' pathfinder algorithm, for use as `init` when initialising the NUTS sampler.
#' If the pathfinder algorithm fails, the function warns and returns `init`.
#'
#' @inheritParams create_stan_args
#' @param init_method A character string, either "random" or "pathfinder".
#' @return `init`, or the fitted object from the pathfinder algorithm
#' @keywords internal
initialise_with_pathfinder <- function(stan, data, init, init_method,
                                       fixed_param, verbose) {
  if (identical(init_method, "pathfinder") && !fixed_param &&
        identical(stan$method, "sampling")) {
    # initialise sampling from the pathfinder estimate of the posterior
    # instead of the supplied `init`
    init <- tryCatch(
      stan$object$pathfinder(
        data = data, seed = stan$seed, refresh = ifelse(verbose, 50, 0)
      ),
      error = function(e) {
        cli_warn(c(
          "!" = "Initialisation with the pathfinder algorithm failed.",
          "i" = "Falling back to the supplied initial values.",
          "x" = conditionMessage(e)
        ))
        init
      }
    )
  }
  init
}

#' Create a List of Stan Arguments
#'
#' @description
#' Generates a list of arguments as required by the stan sampling functions by
#' combining the required options with data, and type of initialisation.
#' Initialisation defaults to random but it is expected that
#' [create_initial_conditions()] will be used.
#'
#' @param stan A list of stan options as generated by [stan_opts()]. Defaults
#' to [stan_opts()]. Can be used to override `data`, `init`, and `verbose`
#' settings if desired.
#'
#' @param data A list of stan data as created by [create_stan_data()]
#'
#' @param init Initial conditions passed to `{rstan}`. Defaults to "random"
#' (initial values randomly drawn between -2 and 2) but can also be a
#' function (as supplied by [create_initial_conditions()]). Overridden when
#' `stan$init_method` is "pathfinder" (see [stan_sampling_opts()]), unless
#' `fixed_param` is `TRUE`.
#'
#' @param model Character, name of the model for which arguments are
#' to be created.
#' @param fixed_param Logical, defaults to `FALSE`. Should arguments be
#' created to sample from fixed parameters (used by simulation functions).
#'
#' @param verbose Logical, defaults to `FALSE`. Should verbose progress
#' messages be returned.
#'
#' @importFrom utils modifyList
#'
#' @return A list of stan arguments
#' @keywords internal
#' @examples
#' \dontrun{
#' # default settings
#' create_stan_args()
#'
#' # increasing warmup
#' create_stan_args(stan = stan_opts(warmup = 1000))
#' }
create_stan_args <- function(stan = stan_opts(),
                             data = NULL,
                             init = "random",
                             model = "estimate_infections",
                             fixed_param = FALSE,
                             verbose = FALSE) {
  if (fixed_param) {
    if (stan$backend == "rstan") {
      stan$algorithm <- "Fixed_param"
    } else if (stan$backend == "cmdstanr") {
      stan$fixed_param <- TRUE
      stan$adapt_delta <- NULL
      stan$max_treedepth <- NULL
    }
  }
  ## generate stan model
  if (is.null(stan$object)) {
    stan$object <- epinow2_stan_model(stan$backend, model)
    stan$backend <- NULL
  }
  init_method <- stan$init_method %||% "random"
  stan$init_method <- NULL
  init <- initialise_with_pathfinder(
    stan, data, init, init_method, fixed_param, verbose
  )
  # cmdstanr doesn't have an init = "random" argument
  if (is.character(init) && init == "random" &&
        inherits(stan$object, "CmdStanModel")) {
    init <- 2
  }
  # set up shared default arguments
  stan_args <- list(
    data = data,
    init = init,
    refresh = ifelse(verbose, 50, 0)
  )
  stan_args <- modifyList(stan_args, stan)
  stan_args$return_fit <- NULL
  # Drop Stan-internal deterministic quantities from rstan monitoring: their
  # NA R-hat would otherwise trigger a spurious convergence warning.
  if (!fixed_param && inherits(stan_args$object, "stanmodel") &&
        is.null(stan_args$pars)) {
    exclude <- character(0)
    if (model %in% c(
      "estimate_infections", "estimate_secondary", "estimate_truncation"
    )) {
      exclude <- c(exclude, "delay_np_pmf_use")
    }
    if (identical(model, "estimate_infections")) {
      exclude <- c(exclude, "gt_rev_pmf")
    }
    # trunc_obs is deterministic, but only worth excluding when noise is fixed
    if (identical(model, "estimate_truncation") &&
          isTRUE(data$params_variable_lookup[data$param_id_sigma] == 0)) {
      exclude <- c(exclude, "trunc_obs")
    }
    if (isTRUE(data$week_effect == 1)) {
      exclude <- c(exclude, "day_of_week_simplex")
    }
    if (length(exclude) > 0) {
      stan_args$pars <- exclude
      stan_args$include <- FALSE
    }
  }
  stan_args
}

##' Build Stan data for estimated nonparametric delays
##'
##' Takes the nonparametric delays and the PMF group boundaries and
##' returns the ragged-array fields that Stan needs to map a
##' normalised Dirichlet draw back into `delay_np_pmf`.
##'
##' Structural zeros (entries where the prior alpha is zero, e.g. the
##' `t = 0` generation-time bin) are dropped from the estimated
##' parameter vector so Stan never sees a `Gamma(0, 1)` rate. Their
##' positions are still held by the fixed `delay_np_pmf` entries and
##' are left untouched at sampling time.
##'
##' @param np_delays A list of nonparametric `dist_spec` objects in
##'   their original order. Each estimated entry carries a Dirichlet
##'   prior (its `$pmf` is a `dist_spec`) whose `alpha` is aligned
##'   with its PMF.
##' @param np_pmf_groups Integer vector of 1-indexed PMF group
##'   boundaries (output of `create_stan_delays()`).
##' @return A named list with `n_np_est`, `np_est_which`,
##'   `np_est_alpha`, `np_est_pos`, `np_est_groups`, and
##'   `np_est_length`. Empty arrays are returned when no delays are
##'   estimated.
##' @keywords internal
build_np_est_data <- function(np_delays, np_pmf_groups) {
  np_estimated <- vapply(np_delays, has_uncertainty, logical(1))
  est_np_indices <- which(np_estimated)
  est_np_delays <- np_delays[np_estimated]
  n_np_est <- sum(np_estimated)

  if (n_np_est == 0L) {
    return(list(
      n_np_est = 0L,
      np_est_which = array(integer(0)),
      np_est_alpha = array(numeric(0)),
      np_est_pos = array(integer(0)),
      np_est_groups = array(1L),
      np_est_length = 0L
    ))
  }

  all_alphas <- list()
  all_pos <- list()
  for (k in seq_along(est_np_delays)) {
    alpha_k <- get_parameters(est_np_delays[[k]]$pmf)$alpha
    np_id <- est_np_indices[k]
    pmf_start <- np_pmf_groups[np_id]
    positive <- which(alpha_k > 0)
    all_alphas[[k]] <- alpha_k[positive]
    all_pos[[k]] <- pmf_start + positive - 1L
  }
  est_np_alphas <- unname(as.numeric(unlist(all_alphas)))
  est_np_positions <- as.integer(unlist(all_pos))
  est_np_lengths <- lengths(all_alphas)

  list(
    n_np_est = n_np_est,
    np_est_which = array(est_np_indices),
    np_est_alpha = array(est_np_alphas),
    np_est_pos = array(est_np_positions),
    np_est_groups = array(c(0, cumsum(est_np_lengths)) + 1),
    np_est_length = sum(est_np_lengths)
  )
}

##' Fixed PMF placeholder for a nonparametric delay
##'
##' @details An estimated (Dirichlet-backed) delay has no fixed PMF, so its
##'   prior mean is used as a placeholder of the right length; Stan
##'   overwrites those entries with the estimated simplex.
##' @param x A nonparametric `dist_spec`.
##' @return The delay's PMF as a numeric vector.
##' @keywords internal
np_fixed_pmf <- function(x) get_pmf(fix_parameters(x, strategy = "mean"))

##' Create delay variables for stan
##'
##' @param ... Named delay distributions. The names are assigned to IDs
##' @param time_points Integer, the number of time points in the data;
##'   determines weight associated with weighted delay priors; default: 1
##' @return A list of variables as expected by the stan model
##' @importFrom purrr transpose map flatten
##' @keywords internal
create_stan_delays <- function(..., time_points = 1L) {
  delays <- list(...)
  delay_names <- names(delays)

  ## discretise
  delays <- map(delays, discretise, strict = FALSE)
  delays <- map(delays, collapse)
  ## get maximum delays
  bounded_delays <- map(delays, function(x) discretise(fix_parameters(x)))
  max_delay <- unname(as.numeric(flatten(map(bounded_delays, max))))
  ## number of different non-empty types
  type_n <- vapply(delays, ndist, integer(1))

  ## Create delay_id_* variables pointing to delay_types_groups index
  ## Similar to param_id_* in create_stan_params()
  delay_ids <- rep(0L, length(type_n))
  delay_ids[type_n > 0] <- seq_len(sum(type_n > 0))
  names(delay_ids) <- paste("delay_id", delay_names, sep = "_")

  ## create "flat version" of delays, i.e. a list of all the delays (including
  ## elements of composite delays)
  if (length(delays) > 1) {
    flat_delays <- do.call(c, delays)
  } else {
    flat_delays <- delays
  }
  parametric <- unname(
    vapply(flat_delays, get_distribution, character(1)) != "nonparametric"
  )
  param_length <- unname(vapply(flat_delays[parametric], function(x) {
    length(get_parameters(x))
  }, numeric(1)))
  nonparam_length <- unname(vapply(flat_delays[!parametric], function(x) {
    length(np_fixed_pmf(x))
  }, numeric(1)))
  distributions <- unname(as.character(
    map(flat_delays[parametric], get_distribution)
  ))

  ## create stan object
  ret <- list(
    n = length(flat_delays),
    n_p = sum(parametric),
    n_np = sum(!parametric),
    types = sum(type_n > 0),
    types_p = array(as.integer(parametric))
  )

  ## delay identifiers
  ret$types_id <- integer(0)
  ret$types_id[ret$types_p == 1] <- seq_len(ret$n_p)
  ret$types_id[ret$types_p == 0] <- seq_len(ret$n_np)
  ret$types_id <- array(ret$types_id)
  ## map delays to identifiers
  ret$types_groups <- array(c(0, cumsum(unname(type_n[type_n > 0]))) + 1)

  ret$params_mean <- array(unname(as.numeric(
    map(flatten(map(flat_delays[parametric], get_parameters)), mean)
  )))
  ret$params_sd <- array(unname(as.numeric(
    map(flatten(map(flat_delays[parametric], get_parameters)), sd)
  )))
  ret$params_sd[is.na(ret$params_sd)] <- 0
  ret$max <- array(max_delay[parametric])

  ret$np_pmf <- array(unname(as.numeric(
    flatten(map(flat_delays[!parametric], np_fixed_pmf))
  )))
  ## get non zero length delay pmf lengths
  ret$np_pmf_groups <- array(c(0, cumsum(nonparam_length)) + 1)
  ## calculate total np pmf length
  ret$np_pmf_length <- sum(nonparam_length)

  ## estimated nonparametric delays
  ret <- c(
    ret,
    build_np_est_data(flat_delays[!parametric], ret$np_pmf_groups)
  )

  ## get non zero length param lengths
  ret$params_groups <- array(c(0, cumsum(param_length)) + 1)
  ## calculate total param length
  ret$params_length <- sum(param_length)
  ## set lower bounds
  ret$params_lower <- array(unname(as.numeric(flatten(
    map(flat_delays[parametric], function(x) {
      lower_bounds(x)[names(get_parameters(x))]
    })
  ))))
  ## assign prior weights
  weight_priors <- vapply(
    delays[parametric], attr, "weight_prior",
    FUN.VALUE = logical(1)
  )
  ret$weight <- array(rep(1, ret$n_p))
  ret$weight[weight_priors] <- time_points
  ## assign distribution
  ret$dist <- array(vapply(
    distributions, pcd_stan_dist_id, integer(1)
  ))

  names(ret) <- paste("delay", names(ret), sep = "_")
  ret <- c(ret, as.list(delay_ids))

  ret
}

#' Prior location and scale on the link scale of a bounded parameter
#'
#' Uses the delta method at the prior mean. Where the mean is not strictly
#' inside the bounds or the standard deviation is not positive, the location is
#' 0 and the scale 1.
#'
#' @param mean,sd Vectors of prior means and standard deviations.
#' @param lower,upper Vectors of bounds.
#' @return A list with elements `loc` and `scale`.
#' @keywords internal
prior_link_scale <- function(mean, sd, lower, upper) {
  lo <- is.finite(lower)
  up <- is.finite(upper)
  d_lo <- ifelse(lo, mean - lower, NA_real_)
  d_up <- ifelse(up, upper - mean, NA_real_)
  link_sd <- fcase(
    lo & up, sd * (upper - lower) / (d_lo * d_up),
    lo, sd / d_lo,
    up, sd / d_up,
    default = sd
  )
  loc <- params_link(mean, lower, upper)
  ok <- is.finite(loc) & is.finite(link_sd) & link_sd > 0
  list(
    loc = ifelse(ok, loc, 0),
    scale = ifelse(ok, link_sd, 1)
  )
}

#' Map a bounded parameter to its link scale
#'
#' @param x Vector of parameter values within `lower` and `upper`.
#' @inheritParams prior_link_scale
#' @return A vector of the same length as `x`.
#' @keywords internal
params_link <- function(x, lower, upper) {
  lo <- is.finite(lower)
  up <- is.finite(upper)
  fcase(
    lo & up, qlogis((x - lower) / (upper - lower)),
    lo, log(x - lower),
    up, log(upper - x),
    default = x
  )
}

##' Create parameters for stan
##'
##' @param params A list of `<EpiNow2.params>` as created by [make_param()]
##'
##' @param seeding_time,t,horizon The seeding time, total modelled time and
##'   forecast horizon, used to set the windows of time-varying states.
##'
##' @return A list of variables as expected by the stan model
##' @importFrom data.table fcase
##' @importFrom purrr transpose
##' @keywords internal
create_stan_params <- function(params, seeding_time = 0L, t = NA_integer_,
                               horizon = NA_integer_) {
  tparams <- transpose(params)
  ## set IDs of any parameters that is NULL to 0 and remove
  null_params <- vapply(tparams$dist, is.null, logical(1))
  null_ids <- rep(0, sum(null_params))
  if (length(null_ids) > 0) {
    names(null_ids) <- paste(
      "param_id", tparams$name[null_params], sep = "_"
    )
    params <- params[!null_params]
    tparams <- transpose(params)
  }

  ## replace each state by its level and append its hyperparameters
  states <- create_state_data(params, seeding_time, t, horizon)
  params <- states$params
  tparams <- transpose(params)

  ## initialise variables
  params_fixed_lookup <- rep(0L, length(params))
  params_variable_lookup <- rep(0L, length(params))

  ## identify fixed/variable parameters
  fixed <- vapply(tparams$dist, get_distribution, character(1)) == "fixed"
  params_fixed_lookup[fixed] <- seq_along(which(fixed))
  params_variable_lookup[!fixed] <- seq_along(which(!fixed))

  ## lower bounds
  lower_bounds <- unlist(tparams$lower_bound[!fixed])
  if (is.null(lower_bounds)) {
    params_lower <- array(numeric(0))
  } else {
    params_lower <- lower_bounds
  }

  ## upper bounds
  params_upper <- vapply(tparams$dist[!fixed], max, numeric(1))

  ## prior distributions
  prior_dist_name <- vapply(
    tparams$dist[!fixed], get_distribution, character(1)
  )
  prior_dist <- fcase(
    prior_dist_name == "lognormal", 0L,
    prior_dist_name == "gamma", 1L,
    prior_dist_name == "normal", 2L
  )
  ## parameters
  prior_dist_params <- lapply(tparams$dist[!fixed], get_parameters)
  prior_dist_params_lengths <- lengths(prior_dist_params)

  ## check none of the parameters are uncertain
  prior_uncertain <- vapply(prior_dist_params, function(x) {
    !all(vapply(x, is.numeric, logical(1)))
  }, logical(1))
  if (any(prior_uncertain)) {
    uncertain_priors <- tparams$name[!fixed][prior_uncertain] # nolint: object_usage_linter
    cli_abort(
      c(
        "!" = "Parameter prior distribution{?s} for {.var {uncertain_priors}}
        cannot have uncertain parameters."
      )
    )
  }

  prior_dist_params <- unlist(prior_dist_params)
  if (is.null(prior_dist_params)) {
    prior_dist_params <- numeric(0)
  }

  ## the prior of these levels applies to the initial value of the state
  params_skip_state_init_prior <- rep(0L, length(params) - sum(fixed))
  init_prior_ids <- states$data$state_param_id[
    states$data$state_prior_on == 1
  ]
  params_skip_state_init_prior[params_variable_lookup[init_prior_ids]] <- 1L
  link_upper <- ifelse(params_skip_state_init_prior == 1, Inf, params_upper)
  prior_link <- prior_link_scale(
    vapply(tparams$dist[!fixed], mean, numeric(1)),
    vapply(tparams$dist[!fixed], sd, numeric(1)),
    params_lower, link_upper
  )

  ## extract distributions and parameters
  ret <- list(
    n_params_variable = length(params) - sum(fixed),
    n_params_fixed = sum(fixed),
    params_lower = array(params_lower),
    params_upper = array(params_upper),
    params_loc = array(prior_link$loc),
    params_scale = array(prior_link$scale),
    params_skip_state_init_prior = array(params_skip_state_init_prior),
    params_fixed_lookup = array(params_fixed_lookup),
    params_variable_lookup = array(params_variable_lookup),
    params_value = array(vapply(
      tparams$dist[fixed], function(x) get_parameters(x)$value, numeric(1)
    )),
    prior_dist = array(prior_dist),
    prior_dist_params_length = sum(prior_dist_params_lengths),
    prior_dist_params = array(prior_dist_params)
  )
  ret$trajectory_param_id <- array(
    which(vapply(params, function(p) isTRUE(p$trajectory), logical(1)))
  )
  ids <- seq_along(params)
  if (length(ids) > 0) {
    names(ids) <- paste("param_id", tparams$name, sep = "_")
  }
  c(ret, states$data, as.list(ids), as.list(null_ids))
}

#' Create the stan data of the time-varying states
#'
#' A parameter with a `<state_spec>` distribution (see [new_state()]) varies
#' over time and keeps the prior of the state for its level. The
#' hyperparameters of the components are appended as new parameters: `bp_sd`
#' for a random walk, and `alpha` and `rho` for a Gaussian process.
#'
#' @param params A list of `<EpiNow2.params>` without `NULL` distributions, so
#'   that positions match the stan parameter ids.
#' @inheritParams create_stan_params
#' @return A list with `params`, in which each state is replaced by its prior
#'   and followed by the hyperparameters, and `data`, the stan data describing
#'   the states.
#' @keywords internal
create_state_data <- function(params, seeding_time, t, horizon) {
  states <- list()
  for (i in seq_along(params)) {
    if (is_state_spec(params[[i]]$dist)) {
      states <- c(
        states, list(state_data(params[[i]], i, seeding_time, t, horizon))
      )
      params[[i]]$dist <- params[[i]]$dist$prior
    }
  }
  states <- Filter(Negate(is.null), states)
  comps <- unlist(lapply(states, `[[`, "components"), recursive = FALSE)
  hyper_params <- unlist(lapply(comps, `[[`, "params"), recursive = FALSE)
  comps <- place_components(comps, length(params))
  is_gp <- vapply(comps, function(comp) comp$type == "gp", logical(1))

  from_states <- function(field) {
    c(integer(0), unlist(lapply(states, `[[`, field)))
  }
  from_comps <- function(field, empty = integer(0)) {
    c(empty, unlist(lapply(comps, `[[`, field)))
  }
  rw_knots_n <- from_comps("rw_knots_n")
  comp_seg_value <- from_comps("comp_seg_value")
  out <- list(
    n_states = length(states),
    state_param_id = from_states("state_param_id"),
    state_link = from_states("state_link"),
    state_prior_on = from_states("state_prior_on"),
    state_length = from_states("state_length"),
    state_n_centre = from_states("state_n_centre"),
    state_comp_n = from_states("state_comp_n"),
    state_seg_n = from_states("state_seg_n"),
    state_seg = from_states("state_seg"),
    n_components = length(comps),
    comp_diff = from_comps("comp_diff"),
    n_rw_components = sum(!is_gp),
    rw_sd_id = from_comps("rw_sd_id"),
    n_rw_knots = sum(rw_knots_n),
    rw_knots_n = rw_knots_n,
    n_comp_segs = length(comp_seg_value),
    comp_seg_value = comp_seg_value,
    n_gp_components = sum(is_gp),
    gp_alpha_id = from_comps("gp_alpha_id"),
    gp_rho_id = from_comps("gp_rho_id"),
    gp_n_free = from_comps("gp_n_free"),
    gp_diff = from_comps("gp_diff"),
    gp_M = from_comps("gp_M"),
    gp_boundary_scale = from_comps("gp_boundary_scale", numeric(0)),
    gp_kernel = from_comps("gp_kernel"),
    gp_nu = from_comps("gp_nu", numeric(0)),
    gp_w0 = from_comps("gp_w0", numeric(0))
  )
  ## stan expects arrays even of length one
  counts <- startsWith(names(out), "n_")
  out[!counts] <- lapply(out[!counts], array)
  list(params = c(params, hyper_params), data = out)
}

#' Stan data of one time-varying state
#'
#' @param param An `<EpiNow2.params>` with a `<state_spec>` distribution.
#' @param id The stan parameter id of `param`.
#' @inheritParams create_stan_params
#' @return `NULL` if no component varies within the free window of the state.
#'   Otherwise a list of the fields of the state in the stan data, and
#'   `components`, a list with the output of [rw_component_data()] or
#'   [gp_component_data()] for each component.
#' @keywords internal
state_data <- function(param, id, seeding_time, t, horizon) {
  state <- param$dist
  name <- param$name
  if (!isTRUE(param$trajectory)) {
    cli_abort(c(
      "!" = "Time-varying {.var {name}} is not supported by this model."
    ))
  }
  if (state$prior_on == "initial" &&
        get_distribution(state$prior) == "fixed") {
    cli_abort(c(
      "!" = "The prior of {.var {name}} cannot be fixed when it varies
      over time."
    ))
  }
  span <- state_window(
    state$future, spans_seeding = name == "I", seeding_time, t, horizon
  )
  ## drop random walks with no knot inside the free window
  state$components <- Filter(
    function(comp) comp$type != "rw" || any(comp$knots <= span$n_free),
    state$components
  )
  if (length(state$components) == 0) {
    return(NULL)
  }
  segs <- state_segments(state$components, span)
  list(
    state_param_id = id,
    state_link = as.integer(state$link == "identity"),
    state_prior_on = as.integer(state$prior_on == "initial"),
    state_length = span$length,
    state_n_centre = span$n_centre,
    state_comp_n = length(state$components),
    state_seg_n = length(segs$start),
    state_seg = segs$seg,
    components = lapply(state$components, function(comp) {
      if (comp$type == "rw") {
        rw_component_data(comp, segs, span)
      } else {
        gp_component_data(comp, segs, span, name)
      }
    })
  )
}

#' Place component ids and values among those of all components
#'
#' Hyperparameters follow the parameters in the order of the components.
#' Gaussian process values are stored after the levels of all random walks.
#'
#' @param comps A list of outputs of [rw_component_data()] or
#'   [gp_component_data()], in the order of the states and their components.
#' @param n_params The number of parameters before the hyperparameters.
#' @return `comps`, with ids and `comp_seg_value` shifted to their positions
#'   among all parameters and all stored component values.
#' @keywords internal
place_components <- function(comps, n_params) {
  n_before <- function(x) cumsum(x) - x
  n_hyper <- vapply(comps, function(comp) length(comp$params), integer(1))
  is_gp <- vapply(comps, function(comp) comp$type == "gp", logical(1))
  n_values <- vapply(comps, `[[`, integer(1), "n_values")
  values_before <- integer(length(comps))
  values_before[!is_gp] <- n_before(n_values[!is_gp])
  values_before[is_gp] <- sum(n_values[!is_gp]) + n_before(n_values[is_gp])
  Map(function(comp, id_offset, value_offset) {
    ids <- endsWith(names(comp), "_id")
    comp[ids] <- lapply(comp[ids], `+`, id_offset)
    comp$comp_seg_value <- comp$comp_seg_value + value_offset
    comp
  }, comps, n_params + n_before(n_hyper), values_before)
}

#' Stan data of a random walk component
#'
#' @param comp A random walk component (see [rw_component()]).
#' @param segs The segments of the state, from [state_segments()].
#' @param span The windows of the state, from [state_window()].
#' @return A list of the fields of the component in the stan data, with
#'   `type` (`"rw"`), `params`, its hyperparameters, and `n_values`, its
#'   number of levels. Ids
#'   (`rw_sd_id`) count from the first hyperparameter of the component and
#'   `comp_seg_value` from its first level.
#' @keywords internal
rw_component_data <- function(comp, segs, span) {
  kept_knots <- comp$knots[comp$knots <= span$n_free]
  list(
    type = "rw",
    comp_diff = comp$diff,
    rw_sd_id = 1L,
    rw_knots_n = length(kept_knots),
    ## walk level at the start of each segment
    comp_seg_value = 1L + findInterval(segs$start, kept_knots),
    ## one level per knot plus an initial level
    n_values = length(kept_knots) + 1L,
    params = list(make_param("bp_sd", comp$sd, lower_bound = 0))
  )
}

#' Stan data of a Gaussian process component
#'
#' @param comp A Gaussian process component (see [gp_component()]).
#' @param name The name of the state, used in error messages.
#' @inheritParams rw_component_data
#' @return A list of the fields of the component in the stan data, with
#'   `type` (`"gp"`), `params`, its hyperparameters, and `n_values`, its
#'   number of values. Ids
#'   (`gp_alpha_id`, `gp_rho_id`) count from the first hyperparameter of the
#'   component and `comp_seg_value` from its first value.
#' @keywords internal
gp_component_data <- function(comp, segs, span, name) {
  gp <- comp$gp
  gp_type <- gp_kernel_type(gp$kernel)
  n_points <- span$n_free - comp$diff
  if (n_points < 2) {
    cli_abort(c(
      "!" = "The Gaussian process on {.var {name}} has fewer than two
      time points to vary over.",
      "i" = "Check the {.arg future} setting."
    ))
  }
  basis <- gp_basis_settings(gp, n_points, gp_type)
  list(
    type = "gp",
    comp_diff = comp$diff,
    gp_alpha_id = 1L,
    gp_rho_id = 2L,
    gp_n_free = span$n_free,
    gp_diff = comp$diff,
    gp_M = as.integer(basis$M),
    gp_boundary_scale = basis$L,
    gp_kernel = gp_type,
    gp_nu = gp$matern_order,
    gp_w0 = gp$w0,
    ## with a Gaussian process every free time point is a segment
    comp_seg_value = segs$start,
    n_values = span$n_free,
    params = list(
      make_param("alpha", gp$alpha, lower_bound = 0),
      make_param("rho", gp$ls, lower_bound = 0)
    )
  )
}

#' Windows over which a state varies and is centred
#'
#' @param future The `future` setting of the state (see [new_state()]).
#' @param spans_seeding Logical, whether the state spans the seeding period
#'   (as latent infections do) or only the observed period and forecast
#'   horizon.
#' @inheritParams create_stan_params
#' @return A list with `length`, the trajectory length; `n_free`, the number
#'   of time points before the state holds its last value; and `n_centre`,
#'   the number over which differenced components are centred (the observed
#'   window, or `n_free` if shorter).
#' @keywords internal
state_window <- function(future, spans_seeding, seeding_time, t, horizon) {
  len <- if (spans_seeding) t else t - seeding_time
  future_rt <- create_future_rt(future, delay = seeding_time)
  n_free <- if (future_rt$fixed) {
    min(len, max(1, len - horizon + future_rt$from))
  } else {
    len
  }
  list(
    length = as.integer(len), n_free = as.integer(n_free),
    n_centre = as.integer(min(len - horizon, n_free))
  )
}

#' Segments of time points over which a state is constant
#'
#' A state with a Gaussian process changes at every time point of its free
#' window. A state made only of random walks changes at their knots. After
#' the free window it holds its last value. The model applies the inverse link
#' once per segment.
#'
#' @param components The components of the state (see [new_state()]).
#' @param span The windows of the state, from [state_window()].
#' @return A list with `start`, the first time point of each segment, and
#'   `seg`, the segment of each time point of the trajectory.
#' @keywords internal
state_segments <- function(components, span) {
  types <- vapply(components, function(comp) comp$type, character(1))
  seg_start <- if (any(types == "gp")) {
    seq_len(span$n_free)
  } else {
    all_knots <- unlist(lapply(components, function(comp) comp$knots))
    sort(unique(c(1L, all_knots[all_knots <= span$n_free])))
  }
  list(
    start = as.integer(seg_start),
    seg = findInterval(seq_len(span$length), seg_start)
  )
}

#' Kernel type of a Gaussian process as used in the Stan model
#'
#' @param kernel Character, the kernel set in [gp_opts()].
#' @return An integer: 0 for squared exponential, 1 for periodic, and 2 for
#'   Matern (including Ornstein-Uhlenbeck).
#' @keywords internal
gp_kernel_type <- function(kernel) {
  fcase(kernel == "se", 0L, kernel == "periodic", 1L, default = 2L)
}

#' Create summary output from infection estimation objects
#'
#'
#' This function creates summary output from infection estimation objects
#' (either `estimate_infections` or `forecast_infections`). It is used
#' internally by [summary.estimate_infections()] and
#' [summary.forecast_infections()] to provide a consistent summary interface.
#'
#' @param object An infection estimation object (either from
#'   [estimate_infections()] or [forecast_infections()]).
#'
#' @param type A character vector of data types to return. Defaults to
#'   "snapshot" but also supports "parameters". "snapshot" returns
#'   a summary at a given date (by default the latest date informed by data).
#'   "parameters" returns summarised parameter estimates that can be further
#'   filtered using `params` to show just the parameters of interest and date.
#'
#' @inheritParams summary.estimate_infections
#'
#' @param CrIs Numeric vector of credible intervals to calculate. Defaults
#'   to c(0.2, 0.5, 0.9).
#'
#' @param ... Additional arguments passed to [report_summary()].
#'
#' @return A `<data.frame>` of summary output, either a snapshot summary
#'   (via [report_summary()]) or parameter summaries (via
#'   [calc_summary_measures()]).
#'
#' @importFrom rlang arg_match
#' @seealso [summary.estimate_infections()] [summary.forecast_infections()]
#'   [report_summary()] [calc_summary_measures()]
#' @keywords internal
create_infection_summary <- function(object,
                                     type = c("snapshot", "parameters"),
                                     target_date = NULL, params = NULL,
                                     CrIs = c(0.2, 0.5, 0.9), ...) {
  type <- arg_match(type)

  samples <- get_samples(object)

  summarised <- calc_summary_measures(
    samples,
    summarise_by = c("date", "variable", "strat", "type"),
    order_by = c("variable", "date"),
    CrIs = CrIs
  )

  if (type == "snapshot") {
    if (is.null(target_date)) {
      target_date <- max(object$observations$date)
    } else {
      target_date <- as.Date(target_date)
    }
    out <- report_summary(
      summarised_estimates = summarised[date == target_date],
      rt_samples = samples[variable == "R"][
        date == target_date, .(sample, value)
      ],
      ...
    )
  } else if (type == "parameters") {
    out <- summarised
    if (!is.null(target_date)) {
      out <- out[date == as.Date(target_date)]
    }
    if (!is.null(params)) {
      out <- out[variable %in% params]
    }
  }
  out[]
}
