#' Estimate a delay distribution using primarycensored
#'
#' @description `r lifecycle::badge("experimental")`
#' Fit a delay distribution accounting for primary and secondary
#' event censoring (double interval censoring) and right
#' truncation.
#' Estimation is done via MCMC using a Stan model that vendors
#' likelihood functions from the
#' \link[primarycensored:primarycensored-package]{primarycensored}
#' package.
#' For more flexible delay distribution modelling (e.g.
#' time-varying delays, partial pooling, or regression on
#' covariates), see the
#' \href{https://epidist.epinowcast.org/}{epidist} package.
#' If you use this function, please cite `primarycensored` in
#' addition to `EpiNow2`.
#'
#' @param data A data.frame with date columns:
#'   - `pdate_lwr` (required): lower bound of primary event date
#'   - `pdate_upr` (optional): upper bound of primary event date
#'     (default: `pdate_lwr + 1`)
#'   - `sdate_lwr` (required): lower bound of secondary event
#'     date
#'   - `sdate_upr` (optional): upper bound of secondary event
#'     date (default: `sdate_lwr + 1`)
#'   - `obs_date` (optional): observation/censoring date
#'     (default: `max(sdate_upr)`)
#'   - `n` (optional): observation count/weight (default: 1)
#'
#' @param prior An uncertain `<dist_spec>` of the delay to estimate, in
#'   which the distribution of each natural parameter is its prior, for
#'   example `LogNormal(meanlog = Normal(1, 1), sdlog = Normal(0.5, 0.5))`
#'   (the default).
#'   The family is read from the object and may be a lognormal, gamma,
#'   normal, exponential or Weibull distribution.
#'   Parameters given as other summaries, such as `mean` and `sd`, are
#'   converted to the natural parameters when the `<dist_spec>` is built.
#'   Every parameter must be uncertain. The `max` of the `<dist_spec>`
#'   is the maximum of the returned delay.
#'   It cannot be combined with `dist` or `priors`.
#'
#' @param dist `r lifecycle::badge("deprecated")` Use `prior` instead.
#'   Character string, the family to fit, with its default priors.
#'
#' @param priors `r lifecycle::badge("deprecated")` Use `prior` instead.
#'   A named list of `<dist_spec>` priors for the natural parameters of
#'   `dist`.
#'
#' @param primary Character string specifying the primary event
#'   distribution. One of:
#'   - `"uniform"` (default): uniform distribution over the
#'     primary window
#'   - `"expgrowth"`: exponential growth distribution.
#'     Requires `primary_params` to supply a fixed growth rate.
#'
#' @param primary_params Numeric vector of parameters for the
#'   primary distribution.
#'   Only used when `primary = "expgrowth"`, in which case it
#'   should be a single numeric value for the growth rate.
#'   The growth rate is passed as fixed data to Stan, not
#'   estimated.
#'
#' @param max_value `r lifecycle::badge("deprecated")` Use the `max` of
#'   `prior` instead.
#'   If neither is given, the maximum upper delay bound in the data is used.
#'
#' @param obs_time_threshold Numeric, multiplier for the
#'   obs-time-to-Inf heuristic. Observations where
#'   `relative_obs_time > max(delay_upr) * obs_time_threshold`
#'   are treated as untruncated. Default 2, following
#'   [epidist](https://epidist.epinowcast.org/). Set to `Inf` to
#'   disable.
#'
#' @param verbose Logical, print progress messages?
#'   Defaults to FALSE.
#'
#' @return An `<estimate_dist>` object (inheriting from
#'   `<epinowfit>`) with components:
#'   \describe{
#'     \item{fit}{The Stan fit object.}
#'     \item{args}{The Stan data list used for fitting.}
#'     \item{data}{The input data.}
#'   }
#'   Use [get_parameters()] to extract the fitted `<dist_spec>`.
#'
#' @details
#' The model fits an interval-censored delay distribution while
#' accounting for:
#' - Primary event censoring (e.g., daily reporting of exposure)
#' - Secondary event censoring (e.g., daily reporting of symptom
#'   onset)
#' - Right truncation (observation window effects)
#' - Per-observation truncation times (via `obs_date`)
#'
#' When a data frame with date columns is provided, observations
#' are aggregated by unique combinations of `(delay_lwr,
#' delay_upr, pwindow, relative_obs_time)` to reduce the number
#' of likelihood evaluations.
#' Observations where the relative observation time is much
#' larger than the maximum observed delay are treated as
#' untruncated (observation time set to infinity).
#'
#' The `primarycensored` Stan functions are vendored (included
#' in the package), so the model is pre-compiled and runs without
#' needing `primarycensored` at runtime.
#'
#' Initial values for the sampler are computed via method-of-moments (MoM)
#' from the aggregated data. Near-zero variance (e.g. identical observed
#' delays) would otherwise give degenerate scale estimates, so scale
#' parameters fall back to their prior means; any non-finite candidate
#' is replaced with a bounded default and clamped within the Stan-declared
#' bounds.
#'
#' ## Limitations
#'
#' - Delay distributions are limited to lognormal, gamma,
#'   normal, exponential, and weibull.
#' - The primary event distribution is limited to uniform or
#'   exponential growth with a fixed rate.
#'   Primary event parameters are not estimated.
#' - Left truncation is not yet exposed (internally set to `-Inf`).
#'
#' @references
#' Park SW, et al. (2024) "Estimating epidemiological delay
#' distributions for infectious diseases."
#' doi:10.1101/2024.01.12.24301247
#'
#' Charniga K, Park SW, et al. (2024) "Best practices for
#' estimating and reporting epidemiological delay
#' distributions of infectious diseases."
#' PLoS Comput Biol 20(10): e1012520.
#' doi:10.1371/journal.pcbi.1012520
#'
#' Please cite `primarycensored` if you use this function;
#' see `citation("primarycensored")`.
#'
#' @seealso `vignette("estimate_dist_workflow", package = "EpiNow2")` for
#'   a worked example, and
#'   [primarycensored::primarycensored-package] for the underlying
#'   censoring methodology.
#'
#' @importFrom checkmate assert_string assert_list assert_number
#'   assert_numeric assert_logical assert_date
#'   assert_data_frame assert_integerish
#' @importFrom stats weighted.mean
#' @inheritParams estimate_infections
#' @export
#' @examples
#' \donttest{
#' # Fit lognormal distribution from date-based linelist
#' if (requireNamespace("primarycensored", quietly = TRUE)) {
#'   set.seed(1)
#'   n <- 100
#'   D <- 30
#'   pdate_lwr <- as.Date("2023-01-01") + rpois(n, 5)
#'   delays_sim <- primarycensored::rprimarycensored(
#'     n = n, rdist = rlnorm,
#'     meanlog = log(5), sdlog = 0.5,
#'     pwindow = 1, D = D
#'   )
#'   linelist <- data.frame(
#'     pdate_lwr = pdate_lwr,
#'     sdate_lwr = pdate_lwr + delays_sim,
#'     obs_date = pdate_lwr + D
#'   )
#'   result <- estimate_dist(
#'     linelist,
#'     prior = LogNormal(meanlog = Normal(1, 1), sdlog = Normal(0.5, 0.5))
#'   )
#' }
#' }
estimate_dist <- function(data,
                          prior = LogNormal(
                            meanlog = Normal(1, 1),
                            sdlog = Normal(0.5, 0.5)
                          ),
                          dist = lifecycle::deprecated(),
                          priors = lifecycle::deprecated(),
                          primary = "uniform",
                          primary_params = numeric(0),
                          stan = stan_opts(),
                          max_value = lifecycle::deprecated(),
                          obs_time_threshold = 2,
                          verbose = FALSE) {
  # Validate inputs
  prior_given <- !missing(prior)
  # Before `prior` was second, the second positional argument was `dist`
  # and the third `priors`
  if (is.character(prior)) {
    if (lifecycle::is_present(dist)) {
      if (lifecycle::is_present(priors)) {
        cli_abort(c(
          "x" = "`priors` is given twice.",
          "i" = "Pass the priors once, as a named list."
        ))
      }
      priors <- dist
    }
    dist <- prior
    prior_given <- FALSE
  }
  if (lifecycle::is_present(dist) || lifecycle::is_present(priors)) {
    if (prior_given) {
      cli_abort(c(
        "x" = "`prior` cannot be combined with `dist` or `priors`.",
        "i" = "Use `prior` alone: it sets the family and the priors."
      ))
    }
    deprecate_warn(
      "1.10.0",
      "estimate_dist(dist)",
      details = "Pass an uncertain <dist_spec> as `prior` instead."
    )
    dist <- if (lifecycle::is_present(dist)) dist else "lognormal"
    assert_string(dist)
    .get_dist_id(dist)
    priors <- if (lifecycle::is_present(priors)) {
      assert_list(priors)
    } else {
      .default_priors(dist)
    }
    max_delay <- NULL
  } else {
    .check_prior(prior)
    dist <- prior$distribution
    priors <- prior$parameters
    max_delay <- .prior_max(prior)
  }
  if (lifecycle::is_present(max_value)) {
    deprecate_warn(
      "1.10.0",
      "estimate_dist(max_value)",
      details = "Set `max` on the `prior` <dist_spec> instead."
    )
    if (!is.null(max_delay)) {
      cli_abort(c(
        "x" = "`max_value` cannot be combined with a `prior` that has a `max`.",
        "i" = "Set the maximum on `prior` only."
      ))
    }
    max_delay <- max_value
  }
  dist_id <- .get_dist_id(dist)
  param_names <- .get_param_names(dist)
  assert_string(primary)
  assert_numeric(primary_params)
  assert_number(obs_time_threshold, lower = 0)
  assert_logical(verbose, len = 1)

  # Validate primary distribution
  primary_id <- switch(primary,
    "uniform" = 1L,
    "expgrowth" = 2L,
    cli_abort(c(
      "x" = "Unsupported primary distribution: {primary}",
      "i" = "Supported: uniform, expgrowth"
    ))
  )
  if (primary == "expgrowth" && length(primary_params) != 1) {
    cli_abort(c(
      "x" = paste(
        "primary_params must be a single numeric value",
        "(growth rate) when primary = \"expgrowth\""
      )
    ))
  }

  # Validate prior names
  if (!setequal(names(priors), param_names)) {
    cli_abort(c(
      "x" = "Invalid prior names for {dist} distribution",
      "i" = paste(
        "Expected: {paste(param_names, collapse = ', ')};",
        "got: {paste(names(priors), collapse = ', ')}"
      )
    ))
  }

  # Convert data to aggregated format
  delay_data <- .prepare_linelist_data(
    data, obs_time_threshold, verbose
  )

  # Build params list
  lbounds <- lower_bounds(dist)
  params <- lapply(param_names, function(name) {
    make_param(
      name, priors[[name]],
      lower_bound = lbounds[[name]]
    )
  })

  # wrap vectors in as.array() so a single row is array[1], not a scalar
  stan_data <- list(
    n = nrow(delay_data),
    delay = as.array(as.integer(delay_data$delay_lwr)),
    delay_upper = as.array(as.numeric(delay_data$delay_upr)),
    n_obs = as.array(as.integer(delay_data$n)),
    pwindow = as.array(as.integer(delay_data$pwindow)),
    D = as.array(as.numeric(delay_data$relative_obs_time)),
    L = as.array(rep(-Inf, nrow(delay_data))),
    dist_id = dist_id,
    primary_id = primary_id,
    n_primary_params = as.integer(length(primary_params)),
    primary_params = array(as.numeric(primary_params))
  )

  # Add params using standard EpiNow2 infrastructure
  stan_data <- c(stan_data, create_stan_params(params))

  if (verbose) {
    cli::cli_alert_info(
      "Fitting {dist} to {sum(stan_data$n_obs)} observations \\
      ({nrow(delay_data)} unique combinations) using \\
      {stan$backend %||% 'rstan'}"
    )
  }

  # MoM initial values (see @details)
  midpoints <- (delay_data$delay_lwr + delay_data$delay_upr) / 2
  obs_weights <- delay_data$n
  wmean <- weighted.mean(midpoints, obs_weights)
  wvar <- weighted.mean(
    (midpoints - wmean)^2, obs_weights
  )
  # clamp variance only; wmean keeps its sign for distributions like normal
  eps <- sqrt(.Machine$double.eps)
  wvar <- max(wvar, eps)
  near_zero_var <- wvar <= eps

  if (near_zero_var) {
    cli_warn(c(
      paste(
        "Near-zero variance in observed delays;",
        "scale parameters cannot be estimated and will",
        "be initialised from the prior."
      ),
      "i" = paste(
        "This often occurs when all observed delays are",
        "identical. Check whether this is expected or",
        "indicates a data issue."
      )
    ))
  }

  # fall back to prior means for scale params when variance is near-zero
  prior_means <- vapply(
    params, function(p) mean(p$dist), numeric(1)
  )

  init_params <- switch(dist,
    "lognormal" = c(
      log(wmean),
      if (near_zero_var) {
        prior_means[2]
      } else {
        sqrt(log(1 + wvar / wmean^2))
      }
    ),
    "gamma" = c(
      if (near_zero_var) prior_means[1] else wmean^2 / wvar,
      if (near_zero_var) prior_means[2] else wmean / wvar
    ),
    "normal" = c(
      wmean,
      if (near_zero_var) prior_means[2] else sqrt(wvar)
    ),
    "exp" = c(1 / wmean),
    "weibull" = c(
      if (near_zero_var) prior_means[1] else 1,
      wmean
    )
  )
  # replace non-finite candidates with a bounded default (see @details)
  safe_default <- pmin(
    pmax(stan_data$params_lower + 0.01, 1),
    stan_data$params_upper - 0.01
  )
  non_finite <- !is.finite(init_params)
  init_params[non_finite] <- safe_default[non_finite]
  init_params <- pmax(
    init_params, stan_data$params_lower + 0.01
  )
  init_params <- pmin(
    init_params, stan_data$params_upper - 0.01
  )
  init_fn <- function() list(params = as.array(init_params))

  fit <- fit_estimate_model(
    stan = stan, data = stan_data, init = init_fn,
    model = "estimate_dist", verbose = verbose
  )

  out <- new_epinowfit(
    data = data,
    args = c(
      stan_data,
      list(
        dist = dist,
        primary = primary,
        max_value = max_delay %||% max(delay_data$delay_upr)
      )
    ),
    fit = fit,
    class = "estimate_dist"
  )

  if (verbose) {
    cli::cli_alert_success("Fitting complete")
  }

  out
}

#' Default priors for each supported distribution
#'
#' @param dist Character distribution name
#' @return A named list of `<dist_spec>` priors
#' @keywords internal
.default_priors <- function(dist) {
  switch(dist,
    "lognormal" = list(meanlog = Normal(1, 1), sdlog = Normal(0.5, 0.5)),
    "gamma" = list(shape = Normal(2, 2), rate = Normal(0.5, 0.5)),
    "normal" = list(mean = Normal(5, 5), sd = Normal(1, 1)),
    "exp" = list(rate = Normal(0.5, 0.5)),
    "weibull" = list(shape = Normal(2, 2), scale = Normal(5, 5))
  )
}

#' Check that a prior is an uncertain single-distribution `<dist_spec>`
#'
#' @param prior The object passed as `prior`.
#' @return `prior`, invisibly if valid; otherwise an error is raised.
#' @keywords internal
.check_prior <- function(prior) {
  is_single <- inherits(prior, "dist_spec") &&
    !is.null(prior$distribution) && !is.null(prior$parameters)
  if (!is_single) {
    cli_abort(c(
      "x" = "{.arg prior} must be a single parametric {.cls dist_spec}.",
      "i" = "For example, {.code LogNormal(meanlog = Normal(1, 1),
        sdlog = Normal(0.5, 0.5))}."
    ))
  }
  .get_param_names(prior$distribution)
  fixed <- !vapply(prior$parameters, inherits, logical(1), "dist_spec")
  if (any(fixed)) {
    cli_abort(c(
      "x" = "{.arg prior} has fixed parameters: \\
        {toString(names(prior$parameters)[fixed])}.",
      "i" = "Every parameter must be uncertain, for example
        {.code Normal(1, 1)}, to be estimated."
    ))
  }
  prior
}

#' Map distribution name to primarycensored ID
#'
#' @param dist Character distribution name
#' @return Integer distribution ID
#' @keywords internal
.get_dist_id <- function(dist) {
  # Map EpiNow2 names to primarycensored names
  pc_name <- switch(dist,
    "lognormal" = "lnorm",
    "exp" = "exp",
    "weibull" = "weibull",
    dist
  )
  tryCatch(
    pcd_stan_dist_id(pc_name, "delay"),
    error = function(e) {
      cli_abort(c(
        "x" = "Unsupported distribution: {dist}",
        "i" = "Supported: lognormal, gamma, normal, exp, weibull"
      ))
    }
  )
}

#' Map distribution name to parameter names
#'
#' @param dist Character distribution name
#' @return Character vector of parameter names
#' @keywords internal
.get_param_names <- function(dist) {
  switch(dist,
    "lognormal" = c("meanlog", "sdlog"),
    "gamma" = c("shape", "rate"),
    "normal" = c("mean", "sd"),
    "exp" = "rate",
    "weibull" = c("shape", "scale"),
    cli_abort(c(
      "x" = "Unsupported distribution: {dist}",
      "i" = "Supported: lognormal, gamma, normal, exp, weibull"
    ))
  )
}

#' Prepare linelist data for delay estimation
#'
#' Converts date-based or numeric delay data into an aggregated format
#' suitable for the primarycensored Stan model. Handles date-to-numeric
#' conversion, computation of derived columns, an obs-time-to-Inf
#' heuristic, and aggregation by unique delay/censoring combinations.
#'
#' @param data A data frame with date columns (`pdate_lwr`,
#'   `sdate_lwr`, and optionally `pdate_upr`, `sdate_upr`,
#'   `obs_date`, `n`).
#' @param obs_time_threshold Numeric multiplier for the
#'   obs-time-to-Inf heuristic. Observations where
#'   `relative_obs_time > max(delay_upr) * obs_time_threshold`
#'   are treated as untruncated. Set to `Inf` to disable.
#' @param verbose Logical, print progress messages?
#' @return A data frame with columns: `delay_lwr`, `delay_upr`,
#'   `pwindow`, `relative_obs_time`, `n`.
#' @importFrom stats aggregate
#' @keywords internal
.prepare_linelist_data <- function(data,
                                   obs_time_threshold = 2,
                                   verbose = FALSE) {
  assert_data_frame(data)

  # Validate required columns
  required <- c("pdate_lwr", "sdate_lwr")
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    cli_abort(c(
      "x" = paste(
        "Data frame must have columns:",
        toString(required)
      ),
      "i" = "Found: {paste(names(data), collapse = ', ')}"
    ))
  }

  # Validate column types
  assert_date(data$pdate_lwr, .var.name = "pdate_lwr")
  assert_date(data$sdate_lwr, .var.name = "sdate_lwr")

  # Validate optional columns if present, default if absent
  if (!is.null(data$pdate_upr)) {
    assert_date(data$pdate_upr, .var.name = "pdate_upr")
  } else {
    data$pdate_upr <- data$pdate_lwr + 1
    if (verbose) {
      cli_inform(
        "Assuming daily primary censoring \\
        (pdate_upr = pdate_lwr + 1)"
      )
    }
  }
  if (!is.null(data$sdate_upr)) {
    assert_date(data$sdate_upr, .var.name = "sdate_upr")
  } else {
    data$sdate_upr <- data$sdate_lwr + 1
    if (verbose) {
      cli_inform(
        "Assuming daily secondary censoring \\
        (sdate_upr = sdate_lwr + 1)"
      )
    }
  }
  if (!is.null(data$obs_date)) {
    assert_date(data$obs_date, .var.name = "obs_date")
  } else {
    data$obs_date <- max(data$sdate_upr)
    if (verbose) {
      cli_inform(
        "No obs_date supplied, using \\
        max(sdate_upr): {max(data$obs_date)}"
      )
    }
  }
  if (!is.null(data$n)) {
    assert_integerish(
      data$n,
      lower = 1, .var.name = "n"
    )
  } else {
    data$n <- 1L
  }

  # Check upper bounds >= lower bounds
  if (any(data$pdate_upr <= data$pdate_lwr)) {
    cli_abort(
      "pdate_upr must be > pdate_lwr for all rows"
    )
  }
  if (any(data$sdate_upr <= data$sdate_lwr)) {
    cli_abort(
      "sdate_upr must be > sdate_lwr for all rows"
    )
  }
  if (any(data$obs_date <= data$pdate_lwr)) {
    cli_abort(
      "obs_date must be > pdate_lwr for all rows"
    )
  }

  # Convert dates to numeric relative to min(pdate_lwr)
  origin <- min(data$pdate_lwr)
  ptime_lwr <- as.numeric(
    difftime(data$pdate_lwr, origin, units = "days")
  )
  ptime_upr <- as.numeric(
    difftime(data$pdate_upr, origin, units = "days")
  )
  stime_lwr <- as.numeric(
    difftime(data$sdate_lwr, origin, units = "days")
  )
  stime_upr <- as.numeric(
    difftime(data$sdate_upr, origin, units = "days")
  )
  obs_time <- as.numeric(
    difftime(data$obs_date, origin, units = "days")
  )

  # Compute derived columns
  delay_lwr <- as.integer(stime_lwr - ptime_lwr)
  delay_upr <- as.integer(ceiling(stime_upr - ptime_lwr))
  pwindow <- as.integer(ptime_upr - ptime_lwr)
  relative_obs_time <- obs_time - ptime_lwr

  # Check for negative delays (sdate_lwr < pdate_lwr)
  n_negative <- sum(delay_lwr < 0)
  if (n_negative > 0) {
    cli_abort(c(
      "x" = paste(
        "{n_negative} observation(s) have sdate_lwr",
        "earlier than pdate_lwr (negative delay)"
      ),
      "i" = "Check your data for date errors."
    ))
  }

  # Validate obs_date >= sdate_upr for each observation
  bad_trunc <- relative_obs_time < delay_upr
  if (any(bad_trunc)) {
    cli_abort(c(
      "x" = paste(
        "{sum(bad_trunc)} observation(s) have obs_date",
        "earlier than sdate_upr"
      ),
      "i" = paste(
        "obs_date must be >= sdate_upr for all rows.",
        "Increase obs_date or check your data."
      )
    ))
  }

  # untruncated heuristic; see @param obs_time_threshold
  max_delay <- max(delay_upr)
  threshold <- max_delay * obs_time_threshold
  far_from_truncation <- relative_obs_time > threshold
  if (verbose && any(far_from_truncation)) {
    cli_inform(
      paste(
        "Setting {sum(far_from_truncation)} observation(s)",
        "with obs_time > {round(threshold, 1)} to",
        "untruncated (Inf)"
      )
    )
  }
  relative_obs_time[far_from_truncation] <- Inf

  # Aggregate by unique combinations
  agg_df <- data.frame(
    delay_lwr = delay_lwr,
    delay_upr = delay_upr,
    pwindow = pwindow,
    relative_obs_time = relative_obs_time,
    n = as.integer(data$n)
  )

  result <- aggregate(
    n ~ delay_lwr + delay_upr + pwindow + relative_obs_time,
    data = agg_df,
    FUN = sum
  )

  if (verbose) {
    cli::cli_alert_info(
      "Aggregated {nrow(agg_df)} observations into \\
      {nrow(result)} unique combinations"
    )
  }

  result
}

#' Extract parameters and convert to dist_spec
#'
#' @param fit A fitted Stan model object.
#' @param dist Character, the distribution name (one of
#'   `"lognormal"`, `"gamma"`, `"normal"`, `"exp"`, or `"weibull"`).
#' @param max_value Numeric, the maximum delay value to retain on
#'   the returned `<dist_spec>`.
#' @return A `<dist_spec>` with posterior mean/sd parameters.
#' @keywords internal
.extract_to_dist_spec <- function(fit, dist, max_value) {
  samples <- extract_stan_samples(fit, pars = "delay_params")

  param_names <- .get_param_names(dist)

  params <- lapply(seq_along(param_names), function(i) {
    Normal(
      mean = mean(samples$delay_params[, i]),
      sd = sd(samples$delay_params[, i])
    )
  })
  names(params) <- param_names

  new_dist_spec(
    params = params, max = max_value, distribution = dist
  )
}

#' Finite maximum of a prior `<dist_spec>`
#'
#' An unconstrained `<dist_spec>` has an infinite or missing maximum. This is
#' returned as `NULL`, and the caller then uses the maximum from the data.
#'
#' @param prior A `<dist_spec>`.
#' @return A single finite number or `NULL`.
#' @keywords internal
#' @noRd
.prior_max <- function(prior) {
  max_delay <- attr(prior, "max")
  if (is.null(max_delay) || !is.finite(max_delay)) {
    return(NULL)
  }
  max_delay
}
