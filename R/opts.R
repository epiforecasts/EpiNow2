#' Generation Time Distribution Options
#'
#' @description
#' Returns generation time parameters in a format for lower level model use.
#'
#' @details Because the discretised renewal equation used in the package does
#'   not support zero generation times, any distribution specified here will be
#'   left-truncated at one, i.e. the first element of the nonparametric or
#'   discretised probability distribution used for the generation time is set to
#'   zero and the resulting distribution renormalised.
#' @rdname generation_time_opts
#' @param dist A delay distribution or series of delay distributions . If no
#'   distribution is given a fixed generation time of 1 will be assumed. `dist`
#'   must be a `<dist_spec>` with a supported distribution family (see
#'   [check_stan_delay()]) and a finite maximum; requirements not met by
#'   `dist` are rejected with an error. If passing a nonparametric
#'   distribution the first element must be zero once any parameter
#'   uncertainty is resolved to the prior mean (see *Details* section); a
#'   nonparametric distribution with a non-zero first element is rejected with
#'   an error, as such generation times are not supported by the model.
#'
#' @param weight_prior Logical; if TRUE (default), any priors given in `dist`
#'   will be weighted by the number of observation data points, in doing so
#'   approximately placing an independent prior at each time step and usually
#'   preventing the posteriors from shifting. If FALSE, no weight
#'   will be applied, i.e. any parameters in `dist` will be treated as a single
#'   parameters.
#' @inheritParams apply_default_cdf_max
#' @param default_cdf_cutoff `r lifecycle::badge("deprecated")` Use
#'   `default_cdf_max` instead.
#' @importFrom cli cli_warn cli_abort col_blue
#' @return A `<generation_time_opts>` object summarising the input delay
#' distributions.
#' @seealso [distspec::Distributions] for how to specify the probability
#' distributions (e.g. `Gamma()`, `LogNormal()`, `Fixed()`), provided by the
#' \pkg{distspec} package and attached automatically with EpiNow2.
#' @seealso [distspec::convert_to_logmean()] [distspec::convert_to_logsd()]
#' [bootstrapped_dist_fit()] [distspec::Gamma()] [distspec::LogNormal()]
#' [distspec::Fixed()]
#' @export
#' @examples
#' # default settings with a fixed generation time of 1
#' generation_time_opts()
#'
#' # A fixed gamma distributed generation time
#' generation_time_opts(Gamma(mean = 3, sd = 2, max = 14))
#'
#' # An uncertain gamma distributed generation time
#' generation_time_opts(
#'   Gamma(
#'     shape = Normal(mean = 3, sd = 1),
#'     rate = Normal(mean = 2, sd = 0.5),
#'     max = 14
#'   )
#' )
#'
#' # An example generation time
#' gt_opts(example_generation_time)
gt_opts <- function(dist = Fixed(1),
                    default_cdf_max = getOption("EpiNow2.cdf_max", 0.999),
                    weight_prior = TRUE,
                    default_cdf_cutoff = lifecycle::deprecated()) {
  cdf_max_set <- !missing(default_cdf_max)
  if (lifecycle::is_present(default_cdf_cutoff)) {
    deprecate_warn(
      "1.10.0", "gt_opts(default_cdf_cutoff)", "gt_opts(default_cdf_max)"
    )
    default_cdf_max <- 1 - default_cdf_cutoff
    cdf_max_set <- TRUE
  }
  if (missing(dist)) {
    cli_warn(
      c(
        "!" = "No generation time distribution given. Using a fixed generation
        time of 1 day, i.e. the reproduction number is the same as the daily
        growth rate.",
        "i" = "If this was intended then this warning can be
        silenced by setting {.var dist = Fixed(1)}'."
      )
    )
  }
  ## apply default CDF level if `dist` is unconstrained
  dist <- apply_default_cdf_max(dist, default_cdf_max, cdf_max_set)
  attr(dist, "weight_prior") <- weight_prior
  attr(dist, "class") <- c("generation_time_opts", class(dist))
  check_generation_time(dist)
  dist
}

#' @rdname generation_time_opts
#' @export
generation_time_opts <- gt_opts

#' Secondary Reports Options
#'
#' @description
#' Returns a list of options defining the secondary model used in
#' [estimate_secondary()]. This model is a combination of a convolution of
#' previously observed primary reports combined with current primary reports
#' (either additive or subtractive). It can optionally be cumulative. See the
#' documentation of `type` for sensible options to cover most use cases and the
#' returned values of [secondary_opts()] for all currently supported options.
#'
#' @param type A character string indicating the type of observation the
#' secondary reports are. Options include:
#'
#' - "incidence": Assumes that secondary reports equal a convolution of
#' previously observed primary reported cases. An example application is deaths
#' from an infectious disease predicted by reported cases of that disease (or
#' estimated infections).
#'
#' - "prevalence": Assumes that secondary reports are cumulative and are
#' defined by currently observed primary reports minus a convolution of
#' secondary reports. An example application is hospital bed usage predicted by
#' hospital admissions.
#'
#' @param ... `r lifecycle::badge("deprecated")` Overwrite the low-level
#' options (`cumulative`, `historic`, `primary_hist_additive`, `current`,
#' `primary_current_additive`) defined by `type`. There is no known use case
#' for combinations of these options other than the ones set by `type`, so
#' passing any of them is deprecated and will be removed in a future release.
#' @importFrom rlang arg_match
#' @seealso [estimate_secondary()]
#' @return A `<secondary_opts>` object of binary options summarising secondary
#' model used in [estimate_secondary()]. Options returned are `cumulative`
#' (should the secondary report be cumulative), `historic` (should a
#' convolution of primary reported cases be used to predict secondary reported
#' cases), `primary_hist_additive` (should the historic convolution of primary
#' reported cases be additive or subtractive), `current` (should currently
#' observed primary reported cases contribute to current secondary reported
#' cases), `primary_current_additive` (should current primary reported cases be
#' additive or subtractive).
#'
#' @export
#' @examples
#' # incidence model
#' secondary_opts("incidence")
#'
#' # prevalence model
#' secondary_opts("prevalence")
secondary_opts <- function(type = c("incidence", "prevalence"), ...) {
  type <- arg_match(type)
  dots <- list(...)
  low_level_opts <- c(
    "cumulative", "historic", "primary_hist_additive",
    "current", "primary_current_additive"
  )
  if (any(names(dots) %in% low_level_opts)) {
    deprecate_warn(
      "1.10.0",
      I("secondary_opts(cumulative/historic/primary_hist_additive/current/primary_current_additive = )"), # nolint: line_length_linter
      details = "There is no known use case for overriding these low-level
      options other than the combinations already set by `type`. Use `type`
      instead."
    )
  }
  if (type == "incidence") {
    opts <- list(
      cumulative = 0,
      historic = 1,
      primary_hist_additive = 1,
      current = 0,
      primary_current_additive = 0
    )
  } else if (type == "prevalence") {
    opts <- list(
      cumulative = 1,
      historic = 1,
      primary_hist_additive = 0,
      current = 1,
      primary_current_additive = 1
    )
  }
  opts <- modifyList(opts, dots)
  attr(opts, "class") <- c("secondary_opts", class(opts))
  opts
}

#' Delay Distribution Options
#'
#' @description
#' Returns delay distributions formatted for usage by downstream
#' functions.
#' @param dist A delay distribution or series of delay distributions. Default is
#'   a fixed distribution with all mass at 0, i.e. no delay. `dist` must be a
#'   `<dist_spec>` with a supported distribution family and a finite maximum
#'   (see [check_stan_delay()]); `dist` not meeting these requirements is
#'   rejected with an error.
#' @inheritParams generation_time_opts
#' @importFrom cli cli_abort
#' @return A `<delay_opts>` object summarising the input delay distributions.
#' @seealso [distspec::convert_to_logmean()] [distspec::convert_to_logsd()]
#' [bootstrapped_dist_fit()] [distspec::Distributions]
#' `vignette("delays")` for background on delay distributions
#' @export
#' @examples
#' # no delays
#' delay_opts()
#'
#' # A single delay that has uncertainty
#' delay <- LogNormal(
#'   meanlog = Normal(1, 0.2),
#'   sdlog = Normal(0.5, 0.1),
#'   max = 14
#' )
#' delay_opts(delay)
#'
#' # A single delay without uncertainty
#' delay <- LogNormal(meanlog = 1, sdlog = 0.5, max = 14)
#' delay_opts(delay)
#'
#' # Multiple delays (in this case twice the same)
#' delay_opts(delay + delay)
delay_opts <- function(dist = Fixed(0),
                       default_cdf_max = getOption("EpiNow2.cdf_max", 0.999),
                       weight_prior = TRUE,
                       default_cdf_cutoff = lifecycle::deprecated()) {
  assert_class(dist, "dist_spec")
  cdf_max_set <- !missing(default_cdf_max)
  if (lifecycle::is_present(default_cdf_cutoff)) {
    deprecate_warn(
      "1.10.0", "delay_opts(default_cdf_cutoff)", "delay_opts(default_cdf_max)"
    )
    default_cdf_max <- 1 - default_cdf_cutoff
    cdf_max_set <- TRUE
  }
  ## apply default CDF level if `dist` is unconstrained
  dist <- apply_default_cdf_max(dist, default_cdf_max, cdf_max_set)
  attr(dist, "weight_prior") <- weight_prior
  attr(dist, "class") <- c("delay_opts", class(dist))
  check_stan_delay(dist)
  dist
}

#' Truncation Distribution Options
#'
#' @description
#' Returns a truncation distribution formatted for usage by
#' downstream functions. See [estimate_truncation()] for an approach to
#' estimate these distributions.
#'
#' @param dist A delay distribution or series of delay distributions reflecting
#' the truncation. It can be specified using the probability distributions
#' interface in `distspec` (See `?distspec::Distributions`) or estimated using
#' [estimate_truncation()], which returns a `dist` object, suited
#' for use here out-of-box. Default is a fixed distribution with maximum 0, i.e.
#' no truncation. As for [delay_opts()], `dist` must be a `<dist_spec>` with a
#' supported distribution family and a finite maximum (see
#' [check_stan_delay()]); `dist` not meeting these requirements is rejected
#' with an error.
#' @param weight_prior Logical; if TRUE, the truncation prior will be weighted
#'   by the number of observation data points, in doing so approximately placing
#'   an independent prior at each time step and usually preventing the
#'   posteriors from shifting. If FALSE (default), no weight will be applied,
#'   i.e. the truncation distribution will be treated as a single parameter.
#'
#' @inheritParams gt_opts
#' @importFrom cli cli_abort
#' @return A `<trunc_opts>` object summarising the input truncation
#' distribution.
#'
#' @seealso [distspec::convert_to_logmean()] [distspec::convert_to_logsd()]
#' [bootstrapped_dist_fit()] [distspec::Distributions]
#' @export
#' @examples
#' # no truncation
#' trunc_opts()
#'
#' # truncation dist
#' trunc_opts(dist = LogNormal(mean = 3, sd = 2, max = 10))
trunc_opts <- function(dist = Fixed(0),
                       default_cdf_max = getOption("EpiNow2.cdf_max", 0.999),
                       weight_prior = FALSE,
                       default_cdf_cutoff = lifecycle::deprecated()) {
  assert_class(dist, "dist_spec")
  cdf_max_set <- !missing(default_cdf_max)
  if (lifecycle::is_present(default_cdf_cutoff)) {
    deprecate_warn(
      "1.10.0", "trunc_opts(default_cdf_cutoff)", "trunc_opts(default_cdf_max)"
    )
    default_cdf_max <- 1 - default_cdf_cutoff
    cdf_max_set <- TRUE
  }
  ## apply default CDF level if `dist` is unconstrained
  dist <- apply_default_cdf_max(dist, default_cdf_max, cdf_max_set)
  attr(dist, "weight_prior") <- weight_prior
  attr(dist, "class") <- c("trunc_opts", class(dist))
  check_stan_delay(dist)
  dist
}

#' Time-Varying Reproduction Number Options
#'
#' @description
#' Defines a list specifying the optional arguments for the time-varying
#' reproduction number. Custom settings can be supplied which override the
#' defaults.
#'
#' @param prior A `<dist_spec>` giving the prior of the initial reproduction
#' number. Ignored if `use_rt` is `FALSE`. Defaults to a LogNormal distribution
#' with mean of 1 and standard deviation of 1: `LogNormal(mean = 1, sd = 1)`.
#' A lower limit of 0 will be enforced automatically.
#'
#' @param use_rt Logical, defaults to `TRUE`. Should Rt be used to generate
#' infections and hence reported cases.
#'
#' @param rw Numeric step size of the random walk, defaults to 0. To specify a
#' weekly random walk set `rw = 7`. For more custom break point settings
#' consider passing in a `breakpoints` variable as outlined in the next section.
#'
#' @param use_breakpoints Logical, defaults to `TRUE`. Should break points be
#' used if present as a `breakpoint` variable in the input data. Break points
#' should be defined as 1 if present and otherwise 0. By default breakpoints
#' are fit jointly with a global non-parametric effect and so represent a
#' conservative estimate of break point changes (alter this by setting
#' `gp = NULL`).
#'
#' @param pop A `<dist_spec>` giving the initial susceptible population size.
#' Used to adjust Rt estimates based on the proportion of the population that
#' is susceptible. Defaults to `Fixed(0)` which means no population adjustment
#' is done. See also `pop_floor` for the numerical stability floor used when
#' population adjustment is enabled. When `pop` is specified, returned Rt
#' estimates are adjusted for susceptible depletion (accounting for population
#' immunity), and unadjusted Rt estimates are also provided in a separate
#' output variable `R_unadjusted`. Adjusted Rt represents the effective
#' reproduction number given the current susceptible population, whilst
#' unadjusted Rt represents the reproduction number that would occur in a fully
#' susceptible population.
#'
#' @param pop_period Character string, defaulting to "forecast". Controls when
#' susceptible population adjustment is applied. "forecast" only applies the
#' adjustment to forecasts whilst "all" applies it to both data and forecasts.
#' Since "all" only makes sense together with a non-zero `pop`, combining
#' `pop_period = "all"` with the default `pop = Fixed(0)` is rejected with an
#' error. Separately, when [estimate_infections()] (or [epinow()]) is run, if
#' `pop` is fixed at a value below the cumulative `confirm` in `data` this is
#' not rejected but produces a warning, since it suggests `pop` is set too
#' low.
#'
#' @param pop_floor Numeric. Minimum susceptible population used as a
#' floor when adjusting for population depletion. This prevents numerical
#' instability (division by zero) when the susceptible population approaches
#' zero. Defaults to 1.0. Can be interpreted as representing a minimal
#' ongoing import level. Note that if pop_floor > 0, cumulative infections
#' can exceed the population size, though this effect is negligible when
#' pop_floor is very small compared to the population size.
#'
#' @param gp_on Character string, defaulting to "R_t-1". Indicates how the
#' Gaussian process, if in use, should be applied to Rt. Currently supported
#' options are applying the Gaussian process to the last estimated Rt (i.e
#' Rt = Rt-1 * GP), and applying the Gaussian process to a global mean (i.e Rt
#' = R0 * GP). Both should produced comparable results when data is not sparse
#' but the method relying on a global mean will revert to this for real time
#' estimates, which may not be desirable.
#'
#' @param growth_method Method used to compute growth rates from Rt. Options
#' are "infections" (default) and "infectiousness". The option "infections"
#' uses the classical approach, i.e. computing the log derivative on the number
#' of new infections. The option "infectiousness" uses an alternative approach
#' by Parag et al., which computes the log derivative of the infectiousness
#' (i.e. the convolution of past infections with the generation time) and
#' shifts it by the mean generation time. This can provide better stability
#' and temporal matching with Rt. Note that, due to the temporal shift the
#' "infectiousness" method results in undefined (NaN) growth rates for the most
#' recent time points (equal to the mean generation time).
#'
#' @references Parag, K. V., Thompson, R. N. & Donnelly, C. A. Are epidemic
#' growth rates more informative than reproduction numbers? Journal of the
#' Royal Statistical Society: Series A (Statistics in Society) 185, S5–S15
#' (2022).
#'
#' @return An `<rt_opts>` object with settings defining the time-varying
#' reproduction number.
#' @inheritParams create_future_rt
#' @importFrom rlang arg_match
#' @importFrom cli cli_abort
#' @importFrom checkmate assert_number
#' @export
#' @examples
#' # default settings
#' rt_opts()
#'
#' # add a custom length scale
#' rt_opts(prior = LogNormal(mean = 2, sd = 1))
#'
#' # add a weekly random walk
#' rt_opts(rw = 7)
rt_opts <- function(prior = LogNormal(mean = 1, sd = 1),
                    use_rt = TRUE,
                    rw = 0,
                    use_breakpoints = TRUE,
                    future = "latest",
                    gp_on = c("R_t-1", "R0"),
                    pop = Fixed(0),
                    pop_period = c("forecast", "all"),
                    pop_floor = 1.0,
                    growth_method = c("infections", "infectiousness")) {
  opts <- list(
    use_rt = use_rt,
    rw = rw,
    use_breakpoints = use_breakpoints,
    future = future,
    gp_on = arg_match(gp_on),
    pop_period = arg_match(pop_period),
    pop_floor = pop_floor,
    growth_method = arg_match(growth_method)
  )
  # replace default settings with those specified by user
  if (opts$rw > 0) {
    opts$use_breakpoints <- TRUE
  }

  assert_class(prior, "dist_spec")

  if (is.numeric(pop)) {
    deprecate_stop(
      "1.9.0",
      "rt_opts(pop = 'must be a `<dist_spec>`')",
      details = paste(
        "Population size must now be specified as a distribution.",
        "For a fixed known population, wrap the value with `Fixed()`.",
        "For example: `rt_opts(pop = Fixed(1000000))`."
      )
    )
  }
  assert_class(pop, "dist_spec")
  opts$pop <- pop
  if (opts$pop_period == "all" && pop == Fixed(0)) {
    cli_abort(
      c(
        "!" = "pop_period = \"all\" but pop is fixed at 0."
      )
    )
  }

  assert_number(pop_floor, lower = 0, finite = TRUE)

  if (opts$use_rt) {
    opts$prior <- prior
  } else if (!missing(prior)) {
    cli_warn(
      c(
        "!" = "Rt {.var prior} is ignored if {.var use_rt} is FALSE."
      )
    )
  }

  attr(opts, "class") <- c("rt_opts", class(opts))
  opts
}

#' Back Calculation Options
#'
#' @description
#' Defines a list specifying the optional arguments for the back calculation
#' of cases. Only used if `rt = NULL`.
#'
#' @param prior A character string defaulting to "reports". Defines the prior
#' to use when deconvolving. Currently implemented options are to use smoothed
#' mean delay shifted reported cases ("reports"), to use the estimated
#' infections from the previous time step seeded for the first time step using
#' mean shifted reported cases ("infections"), or no prior ("none"). Using no
#' prior will result in poor real time performance. No prior and using
#' infections are only supported when a Gaussian process is present . If
#' observed data is not reliable then it a sensible first step is to explore
#' increasing the `prior_window` wit a sensible second step being to no longer
#' use reported cases as a prior (i.e set `prior = "none"`).
#'
#' @param prior_window Integer, defaults to 14 days. The mean centred smoothing
#' window to apply to mean shifted reports (used as a prior during back
#' calculation). 7 days is minimum recommended settings as this smooths day of
#' the week effects but depending on the quality of the data and the amount of
#' information users wish to use as a prior (higher values equalling a less
#' informative prior).
#'
#' @param rt_window Integer, defaults to 1. The size of the centred rolling
#' average to use when estimating Rt. This must be odd so that the central
#' estimate is included.
#' @importFrom rlang arg_match
#' @importFrom cli cli_abort
#'
#' @return A `<backcalc_opts>` object of back calculation settings.
#' @export
#' @examples
#' # default settings
#' backcalc_opts()
backcalc_opts <- function(prior = c("reports", "none", "infections"),
                          prior_window = 14, rt_window = 1) {
  backcalc <- list(
    prior = arg_match(prior),
    prior_window = prior_window,
    rt_window = as.integer(rt_window)
  )
  if (backcalc$rt_window %% 2 == 0) {
    cli_abort(
      c(
        "!" = "{.var rt_window} must be odd in order to
        include the current estimate.",
        "i" = "You have supplied an even number."
      )
    )
  }
  attr(backcalc, "class") <- c("backcalc_opts", class(backcalc))
  backcalc
}

#' Approximate Gaussian Process Settings
#'
#' @description
#' Defines a list specifying the structure of the approximate Gaussian
#' process. Custom settings can be supplied which override the defaults.
#'
#' @param ls A `<dist_spec>` giving the prior distribution of the lengthscale
#' parameter of the Gaussian process kernel on the scale of days. Defaults to
#' a Lognormal distribution with mean 21 days, sd 7 days and maximum 60 days:
#' `LogNormal(mean = 21, sd = 7, max = 60)` (a lower limit of 0 will be
#' enforced automatically to ensure positivity)
#'
#' @param alpha A `<dist_spec>` giving the prior distribution of the magnitude
#' parameter of the Gaussian process kernel. Should be approximately the
#' expected standard deviation of the Gaussian process (logged Rt in case of
#' the renewal model, logged infections in case of the nonmechanistic model).
#' Defaults to a half-normal distribution with mean 0 and sd 0.01:
#' `Normal(mean = 0, sd = 0.01)` (a lower limit of 0 will be enforced
#' automatically to ensure positivity)
#'
#' @param kernel Character string, the type of kernel required. Currently
#' supporting the Matern kernel ("matern"), squared exponential kernel ("se"),
#' Ornstein-Uhlenbeck kernel ("ou"), and the periodic kernel ("periodic").
#'
#' @param matern_order Numeric, defaults to 3/2. Order of Matérn Kernel to use.
#' Common choices are 1/2, 3/2, and 5/2. If `kernel` is set
#' to "ou", `matern_order` will be automatically set to 1/2. Only used if
#' the kernel is set to "matern".
#'
#' @param basis_prop Numeric, the proportion of time points to use as basis
#' functions. Defaults to `NULL`, in which case the number of basis functions
#' is chosen from the lengthscale prior (see Details). Decreasing this value
#' results in a decrease in accuracy but a faster compute time (with
#' increasing it having the opposite effect).
#'
#' @param boundary_scale Numeric, the boundary factor of the approximate
#' Gaussian process relative to the half-range of the time points. Defaults to
#' `NULL`, in which case it is chosen from the lengthscale prior (see Details).
#' Not used by the periodic kernel.
#'
#' @param w0 Numeric, defaults to 1.0. Fundamental frequency for periodic
#' kernel. They are only used if `kernel` is set to "periodic".
#'
#' @details
#' The Gaussian process is approximated using the Hilbert space method of
#' Riutort-Mayol et al. (2023) \doi{10.1007/s11222-022-10167-2}. Its accuracy
#' depends on the boundary factor and number of basis functions relative to
#' the lengthscale. Longer lengthscales need a wider boundary, and shorter
#' lengthscales need more basis functions. By default both are chosen from the
#' 5% and 95% quantiles of the lengthscale prior using the relationships in
#' Section 4.3.1 of that paper, so that lengthscales in this range are
#' approximated accurately. The choice of these quantiles is a convention that
#' covers most of the prior without relying on its extreme tails. The
#' paper starts from a single initial guess at the lengthscale rather than a
#' prior range. The Ornstein-Uhlenbeck kernel (Matern with
#' `matern_order = 1/2`) is not covered by the paper. Its number of basis
#' functions uses a relationship derived for it (see `gp_approx_constants()`).
#' Its boundary uses the Matern 3/2 relationship, which was not re-derived.
#' The periodic kernel has no boundary, and its number of basis functions is
#' chosen from the 5% quantile using Appendix B. After fitting, a warning is
#' given if the posterior median lengthscale lies
#' outside the range that the approximation represents accurately.
#'
#' @importFrom rlang arg_match
#' @importFrom cli cli_abort cli_warn
#' @return A `<gp_opts>` object of settings defining the Gaussian process
#' @export
#' @examples
#' # default settings
#' gp_opts()
#'
#' # add a custom length scale
#' gp_opts(ls = LogNormal(mean = 4, sd = 1, max = 20))
#'
#' # use periodic kernel
#' gp_opts(kernel = "periodic")
#'
#' # set the approximation manually
#' gp_opts(basis_prop = 0.2, boundary_scale = 1.5)
gp_opts <- function(basis_prop = NULL,
                    boundary_scale = NULL,
                    ls = LogNormal(mean = 21, sd = 7, max = 60),
                    alpha = Normal(mean = 0, sd = 0.01),
                    kernel = c("matern", "se", "ou", "periodic"),
                    matern_order = 3 / 2,
                    w0 = 1.0) {
  kernel <- arg_match(kernel)
  if (kernel == "se") {
    matern_order <- Inf
  } else if (kernel == "ou") {
    matern_order <- 1 / 2
  } else if (
    !(is.infinite(matern_order) || matern_order %in% c(1 / 2, 3 / 2, 5 / 2))
  ) {
    cli_warn(
      c(
        "!" = "Uncommon Matern kernel order supplied.",
        "i" = "Use one of `1 / 2`, `3 / 2`, or `5 / 2`" # nolint
      )
    )
  }
  if (is.null(basis_prop) ||
        (is.null(boundary_scale) && kernel != "periodic")) {
    check_gp_ls_prior(ls)
  }

  gp <- list(
    basis_prop = basis_prop,
    boundary_scale = boundary_scale,
    ls = ls,
    alpha = alpha,
    kernel = kernel,
    matern_order = matern_order,
    w0 = w0
  )

  attr(gp, "class") <- c("gp_opts", class(gp))
  gp
}

# nolint start
#' Observation Model Options
#'
#' @description
#' Defines a list specifying the structure of the observation
#' model. Custom settings can be supplied which override the defaults.
#' @param family Character string defining the observation model. Options are
#'   Negative binomial ("negbin"), the default, and Poisson.
#' @param dispersion A `<dist_spec>` specifying a prior on the dispersion
#'   parameter of the reporting process, used only if `familiy` is "negbin".
#'   Internally parameterised such that this parameter is one over the square
#'   root of the `phi` parameter for overdispersion of the
#'   [negative binomial distribution](https://mc-stan.org/docs/functions-reference/unbounded_discrete_distributions.html#neg-binom-2-log).
#'   Defaults to a half-normal distribution with mean of 0 and
#'   standard deviation of 0.25: `Normal(mean = 0, sd = 0.25)`. A lower limit of
#'   zero will be enforced automatically.
#' @param weight Numeric, defaults to 1. Weight to give the observed data in the
#'   log density.
#' @param week_effect Logical defaulting to `TRUE`. Should a day of the week
#'   effect be used in the observation model.
#' @param week_length Numeric assumed length of the week in days, defaulting to
#'   7 days. This can be modified if data aggregated over a period other than a
#'   week or if data has a non-weekly periodicity.
#' @param scale A `<dist_spec>` specifying a prior on the scaling factor to be
#'   applied to map latent infections (convolved to date of report).  Defaults
#'   to a fixed value of 1, i.e. no scaling: `Fixed(1)`. A lower limit of zero
#'   will be enforced automatically. If setting to a prior distribution and no
#'   overreporting is expected, it might be sensible to set a maximum of 1 via
#'   the `max` option when declaring the distribution.
#' @param likelihood Logical, defaults to `TRUE`. Should the likelihood be
#'   included in the model.
#' @param return_likelihood Logical, defaults to `FALSE`. Should the likelihood
#'   be returned by the model.
#' @param type A character string indicating how observations relate to
#'   latent infections, used by [estimate_infections()] and
#'   [simulate_infections()]. Options are:
#'
#'   - "incidence" (default): observations are a convolution of latent
#'   infections with a reporting delay, i.e. each infection contributes to the
#'   observation exactly once. An example is deaths or hospital admissions
#'   arising from infections.
#'
#'   - "prevalence": observations are a convolution of latent infections with
#'   a kernel describing how long each infection remains in the observed
#'   state. Without `duration` set, that kernel is the survival function of
#'   the reporting delay: the state is entered at infection and left once the
#'   delay elapses, as in current infections. With `duration` set, the state
#'   is instead entered only after the reporting delay and left once
#'   `duration` has elapsed. The kernel then becomes the density of the
#'   reporting delay convolved with the complement of the CDF of `duration`;
#'   an example is hospital bed occupancy, entered at admission and left at
#'   discharge, with `delays` (in [delay_opts()]) describing the delay to
#'   admission and `duration` the length of stay. Note that
#'   [estimate_infections()] requires a generative (`rt`) model to fit
#'   prevalence-type data, as the deconvolution approach used when `rt = NULL`
#'   assumes incidence-type observations.
#' @param duration A `<dist_spec>` specifying the time an observation spends
#'   in the prevalent state once entered (e.g. hospital length of stay), used
#'   only when `type = "prevalence"`; see `type` for how it enters the model.
#'   Defaults to `NULL`. Ignored, with a warning, when `type` is "incidence".
#' @importFrom rlang arg_match
#' @importFrom cli cli_inform cli_abort
#' @return An `<obs_opts>` object of observation model settings.
#' @export
#' @examples
#' # default settings
#' obs_opts()
#'
#' # Turn off day of the week effect
#' obs_opts(week_effect = FALSE)
#'
#' # Scale reported data
#' obs_opts(scale = Normal(mean = 0.2, sd = 0.02))
#'
#' # Fit to prevalence data (e.g. current infections)
#' obs_opts(type = "prevalence")
#'
#' # Fit to hospital bed occupancy, given the delay to admission in `delays`
#' # and a length of stay of around 5 days
#' obs_opts(
#'   type = "prevalence", duration = LogNormal(mean = 5, sd = 2, max = 20)
#' )
# nolint end
obs_opts <- function(family = c("negbin", "poisson"),
                     dispersion = Normal(mean = 0, sd = 0.25),
                     weight = 1,
                     week_effect = TRUE,
                     week_length = 7,
                     scale = Fixed(1),
                     likelihood = TRUE,
                     return_likelihood = FALSE,
                     type = c("incidence", "prevalence"),
                     duration = NULL) {
  family <- arg_match(family)
  type <- arg_match(type)
  if (family != "negbin") {
    if (!missing(dispersion)) {
      cli_warn(
        "{.field dispersion} is ignored when {.field family} is
          {.val {family}} and will be dropped."
      )
    }
    dispersion <- NULL
  }
  if (!is.null(duration)) {
    assert_class(duration, "dist_spec")
    if (type != "prevalence") {
      cli_warn(
        "{.field duration} is ignored when {.field type} is
          {.val {type}} and will be dropped."
      )
      duration <- NULL
    } else {
      duration <- apply_default_cdf_max(
        duration, getOption("EpiNow2.cdf_max", 0.999), FALSE
      )
      check_stan_delay(duration)
      attr(duration, "weight_prior") <- TRUE
    }
  }
  obs <- list(
    family = family,
    dispersion = dispersion,
    weight = weight,
    week_effect = week_effect,
    week_length = week_length,
    scale = scale,
    likelihood = likelihood,
    return_likelihood = return_likelihood,
    type = type,
    duration = duration
  )

  if (!is.null(obs$dispersion)) {
    assert_class(obs$dispersion, "dist_spec")
  }
  assert_class(obs$scale, "dist_spec")

  attr(obs, "class") <- c("obs_opts", class(obs))
  obs
}

#' Stan Sampling Options
#'
#' @description
#'  Defines a list specifying the arguments passed to either [rstan::sampling()]
#'  or [cmdstanr::sample()]. Custom settings can be supplied which override the
#'  defaults.
#'
#' @param cores Number of cores to use when executing the chains in parallel,
#'  which defaults to 1 but it is recommended to set the mc.cores option to be
#'  as many processors as the hardware and RAM allow (up to the number of
#'  chains).
#'
#' @param warmup Numeric, defaults to 500. Number of warmup samples per chain.
#'
#' @param samples Numeric, default 2000. Overall number of posterior samples.
#' When using multiple chains iterations per chain is samples / chains.
#'
#' @param chains Numeric, defaults to 4. Number of MCMC chains to use.
#'
#' @param control List, defaults to empty. control parameters to pass to
#' underlying `rstan` function. By default `adapt_delta = 0.9` and
#' `max_treedepth = 12` though these settings can be overwritten.
#'
#' @param save_warmup Logical, defaults to FALSE. Should warmup progress be
#' saved.
#'
#' @param seed Numeric, defaults uniform random number between 1 and 1e8. Seed
#' of sampling process.
#'
#' @param future Logical, defaults to `FALSE`. Should stan chains be run in
#' parallel using `future`. This allows users to have chains fail gracefully
#' (i.e when combined with `max_execution_time`). Should be combined with a
#' call to [future::plan()].
#'
#' @param max_execution_time Numeric, defaults to Inf (seconds). If set wil
#' kill off processing of each chain if not finished within the specified
#' timeout. When more than 2 chains finish successfully estimates will still be
#' returned. If less than 2 chains return within the allowed time then
#' estimation will fail with an informative error.
#'
#' @param init_method A character string, defaulting to "random". Determines
#' how sampling is initialised. The default "random" initialises each chain
#' from a random point (or the values supplied by `init` when calling
#' [create_stan_args()]). Setting this to "pathfinder" instead runs the
#' pathfinder algorithm first, using its estimate of the posterior to
#' initialise sampling; this requires the "cmdstanr" backend.
#'
#' @inheritParams stan_opts
#'
#' @param ... Additional parameters to pass to [rstan::sampling()] or
#' [cmdstanr::sample()].
#' @importFrom utils modifyList
#' @importFrom cli cli_warn cli_abort col_blue
#' @return A list of arguments to pass to [rstan::sampling()] or
#' [cmdstanr::sample()].
#' @export
#' @examples
#' stan_sampling_opts(samples = 2000)
#'
#' # initialise sampling using the pathfinder algorithm
#' stan_sampling_opts(backend = "cmdstanr", init_method = "pathfinder")
stan_sampling_opts <- function(cores = getOption("mc.cores", 1L),
                               warmup = 500,
                               samples = 2000,
                               chains = 4,
                               control = list(),
                               save_warmup = FALSE,
                               seed = as.integer(runif(1, 1, 1e8)),
                               future = FALSE,
                               max_execution_time = Inf,
                               backend = c("rstan", "cmdstanr"),
                               init_method = c("random", "pathfinder"),
                               ...) {
  dot_args <- list(...)
  backend <- arg_match(backend)
  init_method <- arg_match(init_method)
  if (init_method == "pathfinder" && backend != "cmdstanr") {
    cli_abort(
      c(
        "!" = "Backend must be set to {col_blue(\"cmdstanr\")} to
        initialise sampling using the pathfinder algorithm.",
        "i" = "Change {.var backend} to {col_blue(\"cmdstanr\")}."
      )
    )
  }
  opts <- list(
    chains = chains,
    save_warmup = save_warmup,
    seed = seed,
    future = future,
    max_execution_time = max_execution_time,
    init_method = init_method
  )
  control_def <- list(adapt_delta = 0.9, max_treedepth = 12)
  control_def <- modifyList(control_def, control)
  if (any(c("iter", "iter_sampling") %in% names(dot_args))) {
    cli_warn(
      c(
        "!" = "Number of samples must be specified using the {.var samples}
      and {.var warmup} arguments rather than {.var iter} or
      {.var iter_sampliing}.",
        "i" = "Supplied {.var iter} or {.var iter_sampliing} will be ignored."
      )
    )
  }
  dot_args$iter <- NULL
  dot_args$iter_sampling <- NULL
  if (backend == "rstan") {
    opts <- c(opts, list(
      cores = cores,
      warmup = warmup,
      control = control_def,
      iter = ceiling(samples / opts$chains) + warmup
    ))
  } else if (backend == "cmdstanr") {
    opts <- c(opts, list(
      parallel_chains = cores,
      iter_warmup = warmup,
      iter_sampling = ceiling(samples / opts$chains)
    ), control_def)
  }
  c(opts, dot_args)
}

#' Stan Variational Bayes Options
#'
#' @description
#' Defines a list specifying the arguments passed to [rstan::vb()] or
#' [cmdstanr::variational()]. Custom settings can be supplied which override the
#' defaults.
#'
#' @param samples Numeric, default 2000. Overall number of approximate posterior
#' samples.
#'
#' @param trials Numeric, defaults to 10. Number of attempts to use
#' rstan::vb()] before failing.
#'
#' @param iter Numeric, defaulting to 10000. Number of iterations to use in
#' [rstan::vb()].
#'
#' @param ... Additional parameters to pass to [rstan::vb()] or
#' [cmdstanr::variational()], depending on the chosen backend.
#'
#' @return A list of arguments to pass to [rstan::vb()] or
#'   [cmdstanr::variational()], depending on the chosen backend.
#' @export
#' @examples
#' stan_vb_opts(samples = 1000)
stan_vb_opts <- function(samples = 2000,
                         trials = 10,
                         iter = 10000, ...) {
  opts <- list(
    trials = trials,
    iter = iter,
    output_samples = samples
  )
  c(opts, ...)
}

#' Stan Laplace algorithm Options
#'
#' @description `r lifecycle::badge("experimental")`
#' Defines a list specifying the arguments passed to [cmdstanr::laplace()].
#'
#' @inheritParams stan_opts
#' @inheritParams stan_vb_opts
#' @param ... Additional parameters to pass to [cmdstanr::laplace()].
#' @importFrom cli cli_abort col_blue
#' @return A list of arguments to pass to [cmdstanr::laplace()].
#' @export
#' @examples
#' stan_laplace_opts()
stan_laplace_opts <- function(backend = "cmdstanr",
                              trials = 10,
                              ...) {
  if (backend != "cmdstanr") {
    cli_abort(
      c(
        "!" = "Backend must be set to {col_blue(\"cmdstanr\")} to use
        the Laplace algorithm.",
        "i" = "Change {.var backend} to col_blue(\"cmdstanr\")}."
      )
    )
  }
  c(list(trials = trials), ...)
}

#' Stan pathfinder algorithm Options
#'
#' @description `r lifecycle::badge("experimental")`
#' Defines a list specifying the arguments passed to [cmdstanr::laplace()].
#'
#' @inheritParams stan_opts
#' @inheritParams stan_vb_opts
#' @param ... Additional parameters to pass to [cmdstanr::laplace()].
#' @importFrom cli cli_abort col_blue
#' @return A list of arguments to pass to [cmdstanr::laplace()].
#' @export
#' @examples
#' stan_laplace_opts()
stan_pathfinder_opts <- function(backend = "cmdstanr",
                                 samples = 2000,
                                 trials = 10,
                                 ...) {
  if (backend != "cmdstanr") {
    cli_abort(
      c(
        "!" = "Backend must be set to {col_blue(\"cmdstanr\")} to use
        the pathfinder algorithm.",
        "i" = "Change {.var backend} to col_blue(\"cmdstanr\")}."
      )
    )
  }
  opts <- list(
    trials = trials,
    draws = samples
  )
  c(opts, ...)
}

#' Stan Options
#'
#' @description
#' Defines a list specifying the arguments passed to underlying stan
#' backend functions via [stan_sampling_opts()] and [stan_vb_opts()]. Custom
#' settings can be supplied which override the defaults.
#'
#' @param object Stan model object. By default uses the compiled package
#' default if using the "rstan" backend, and the default model obtained using
#' [epinow2_cmdstan_model()] if using the "cmdstanr" backend.
#'
#' @param samples Numeric, defaults to 2000. Number of posterior samples.
#' @param method A character string, defaulting to sampling. Currently supports
#' MCMC sampling ("sampling") or approximate posterior sampling via
#' variational inference ("vb") and, as experimental features if the
#' "cmdstanr" backend is used, approximate posterior sampling with the
#' laplace algorithm ("laplace") or pathfinder ("pathfinder").
#'
#' @param backend Character string indicating the backend to use for fitting
#' stan models. Supported arguments are "rstan" (default) or "cmdstanr".
#'
#' @param return_fit Logical, defaults to TRUE. Should the fit stan model be
#' returned.
#'
#' @param ... Additional parameters to pass to underlying option functions,
#'   [stan_sampling_opts()] or [stan_vb_opts()], depending on the method. When
#'   `method` is "sampling" this includes `init_method`, which can be set to
#'   "pathfinder" to initialise sampling using the pathfinder algorithm (see
#'   [stan_sampling_opts()]).
#'
#' @importFrom rlang arg_match
#' @importFrom cli cli_abort cli_warn col_blue
#' @return A `<stan_opts>` object of arguments to pass to the appropriate
#' rstan functions.
#' @export
#' @seealso [stan_sampling_opts()] [stan_vb_opts()]
#' @examples
#' # using default of [rstan::sampling()]
#' stan_opts(samples = 1000)
#'
#' # using vb
#' stan_opts(method = "vb")
#'
#' # initialise sampling using the pathfinder algorithm
#' stan_opts(backend = "cmdstanr", init_method = "pathfinder")
stan_opts <- function(object = NULL,
                      samples = 2000,
                      method = c("sampling", "vb", "laplace", "pathfinder"),
                      backend = c("rstan", "cmdstanr"),
                      return_fit = TRUE,
                      ...) {
  method <- arg_match(method)
  backend_passed <- !missing(backend)
  backend <- arg_match(backend)
  if (backend == "cmdstanr" && !requireNamespace("cmdstanr", quietly = TRUE)) {
    cli_abort(
      c(
        "x" = "The {col_blue('cmdstanr')} R package is not installed.",
        "i" = "Install it from {.url https://github.com/stan-dev/cmdstanr}
        to use the {col_blue('cmdstanr')} backend."
      )
    )
  }
  opts <- list()
  if (!is.null(object)) {
    if (backend_passed) {
      cli_warn(
        c(
          "!" = "{.var backend} option will be ignored as a stan model
        object has been passed."
        )
      )
    }
    if (inherits(object, "stanmodel")) {
      backend <- "rstan"
    } else if (inherits(object, "CmdStanModel")) {
      backend <- "cmdstanr"
    } else {
      cli_abort(
        c(
          "!" = "{.var object} must be a stan model object."
        )
      )
    }
  } else {
    backend <- arg_match(backend, values = c("rstan", "cmdstanr"))
    opts <- c(opts, list(backend = backend))
  }
  opts <- c(opts, list(
    object = object,
    method = method
  ))
  opts <- switch(method,
    sampling = c(
      opts, stan_sampling_opts(samples = samples, backend = backend, ...)
    ),
    vb = c(
      opts, stan_vb_opts(samples = samples, ...)
    ),
    laplace = c(
      opts, stan_laplace_opts(backend = backend, ...)
    ),
    pathfinder = c(
      opts, stan_pathfinder_opts(samples = samples, backend = backend, ...)
    )
  )

  opts <- c(opts, list(return_fit = return_fit))
  attr(opts, "class") <- c("stan_opts", class(opts))
  opts
}

#' Forecast options
#' @description
#' Defines a list specifying the arguments passed to underlying stan
#' backend functions via [stan_sampling_opts()] and [stan_vb_opts()]. Custom
#' settings can be supplied which override the defaults.
#'
#' @param horizon Numeric, defaults to 7. Number of days into the future to
#' forecast.
#' @param accumulate Integer, the number of days to accumulate in forecasts, if
#'   any. If not given and observations are accumulated at constant frequency in
#'   the data used for fitting then the same accumulation will be used in
#'   forecasts unless set explicitly here.
#' @return A `<forecast_opts>` object of forecast setting.
#' @seealso [fill_missing()]
#' @export
#' @examples
#' forecast_opts(horizon = 28, accumulate = 7)
forecast_opts <- function(horizon = 7, accumulate) {
  opts <- list(
    horizon = horizon
  )
  if (!missing(accumulate)) {
    opts$accumulate <- accumulate
  }
  attr(opts, "class") <- c("forecast_opts", class(opts))
  opts
}

#' Forecast optiong
#'
#' @description
#' Define a list of `_opts()` to pass to [regional_epinow()] `_opts()` accepting
#' arguments. This is useful when different settings are needed between regions
#' within a single [regional_epinow()] call. Using [opts_list()] the defaults
#' can be applied to all regions present with an override passed to regions as
#' necessary (either within [opts_list()] or externally).
#'
#' @param opts An `_opts()` function call such as [rt_opts()].
#'
#' @param reported_cases A data frame containing a `region` variable
#' indicating the target regions.
#'
#' @param ... Optional override for region defaults, named by region (e.g.
#' `realland = rt_opts(rw = 7)`). See the examples for use case. Names that do
#' not match a region present in `reported_cases$region` are not rejected;
#' the corresponding override is silently unused since [regional_epinow()]
#' only ever looks up settings for regions actually present in the data.
#'
#' @importFrom purrr list_assign
#'
#' @return A named list of options per region which can be passed to the `_opt`
#' accepting arguments of `regional_epinow`.
#' @seealso [regional_epinow()] [rt_opts()]
#' @export
#' @examples
#' # uses example case vector
#' cases <- example_confirmed[1:40]
#' cases <- data.table::rbindlist(list(
#'   data.table::copy(cases)[, region := "testland"],
#'   cases[, region := "realland"]
#' ))
#'
#' # default settings
#' opts_list(rt_opts(), cases)
#'
#' # add a weekly random walk in realland
#' opts_list(rt_opts(), cases, realland = rt_opts(rw = 7))
#'
#' # add a weekly random walk externally
#' rt <- opts_list(rt_opts(), cases)
#' rt$realland$rw <- 7
#' rt
opts_list <- function(opts, reported_cases, ...) {
  regions <- unique(reported_cases$region)
  default <- rep(list(opts), length(regions))
  names(default) <- regions
  list_assign(default, ...)
}

#' Filter Options for a Target Region
#'
#' @description
#' A helper function that allows the selection of region specific settings if
#' present and otherwise applies the overarching settings.
#'
#' @param opts Either a list of calls to an `_opts()` function or a single
#' call to an `_opts()` function.
#'
#' @param region A character string indicating a region of interest.
#'
#' @return A list of options
filter_opts <- function(opts, region) {
  if (region %in% names(opts)) {
    out <- opts[[region]]
  } else {
    out <- opts
  }
  out
}

#' Apply default CDF level to a <dist_spec> if it is unconstrained
#'
#' @param dist A <dist_spec>
#' @param default_cdf_max Numeric; default CDF level to keep the distribution up
#'   to if an unconstrained distribution is passed as `dist`. If `dist` is
#'   already constrained by having a maximum or CDF level this is ignored. Note
#'   that this can only be done for <dist_spec> objects with fixed parameters.
#'   Defaults to `getOption("EpiNow2.cdf_max", 0.999)`, so a session-wide
#'   default can be set with, e.g., `options(EpiNow2.cdf_max = 0.995)`.
#' @param cdf_max_set Logical; whether the default CDF level has been set by
#'   the user; if yes and `dist` is constrained a warning is issued
#' @importFrom cli cli_inform cli_warn
#'
#' @return A <dist_spec> with the default CDF level set if previously not
#'   constrained
#' @keywords internal
apply_default_cdf_max <- function(dist, default_cdf_max, cdf_max_set) {
  if (!is_constrained(dist) && !has_uncertainty(dist)) {
    # nolint start: duplicate_argument_linter
    cli_inform(
      c(
        "i" = "Unconstrained distributon passed as a delay. ",
        "i" = "Constraining with default CDF level {default_cdf_max}.",
        "i" = "To silence this message, specify delay distributions
      with {.var max} or {.var default_cdf_max}."
      )
    )
    # nolint end
    dist <- distspec::bound_dist( # nolint: namespace_linter.
      dist, cdf_max = default_cdf_max
    )
  } else if (cdf_max_set) {
    cli_warn(
      c(
        "!" = "Ignoring given default CDF level.",
        "i" = "Distribution is already constrained."
      )
    )
  }
  dist
}
