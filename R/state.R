#' Construct the internal specification of a time-varying state
#'
#' A state is a parameter that varies over time. On the link scale, its
#' trajectory is a level plus the sum of its components.
#'
#' @param prior A `<dist_spec>` giving the prior of the state.
#' @param prior_on Character, where `prior` applies: `"mean"` (the level) or
#'   `"initial"` (the initial value of the trajectory).
#' @param link Character, the scale on which the components add: `"log"` or
#'   `"identity"`.
#' @param components A list of components, each built by [gp_component()] or
#'   [rw_component()].
#' @param future What the trajectory does over the forecast horizon, as in
#'   [rt_opts()]: `"latest"`, `"project"`, `"estimate"`, or an integer giving
#'   the time point, relative to the end of the data, from which it is held.
#' @return A `<state_spec>` object.
#' @keywords internal
new_state <- function(prior, prior_on = c("mean", "initial"),
                      components = list(), future = "latest",
                      link = c("log", "identity")) {
  state <- list(
    prior = prior,
    prior_on = arg_match(prior_on),
    link = arg_match(link),
    future = future,
    components = components
  )
  class(state) <- c("state_spec", "list")
  state
}

#' Build a Gaussian process component
#'
#' @param gp A `<gp_opts>` object of Gaussian process settings.
#' @param diff Logical, whether the Gaussian process acts on first differences
#'   (`TRUE`) or on the level itself (`FALSE`).
#' @return A component list for [new_state()].
#' @keywords internal
gp_component <- function(gp, diff) {
  list(type = "gp", gp = gp, diff = as.integer(diff))
}

#' Build a random walk component
#'
#' The walk acts on first differences and steps at each knot.
#'
#' @param knots Integer vector of the time points at which the walk steps.
#' @param sd A `<dist_spec>` giving the prior on the standard deviation of the
#'   steps.
#' @return A component list for [new_state()].
#' @keywords internal
rw_component <- function(knots, sd = Normal(mean = 0, sd = 0.1)) {
  assert_integerish(knots, lower = 1)
  list(type = "rw", knots = sort(as.integer(knots)), sd = sd, diff = 1L)
}

#' Test whether an object is a time-varying state specification
#'
#' @param x An object to test.
#' @return Logical, `TRUE` if `x` is a `<state_spec>`.
#' @keywords internal
is_state_spec <- function(x) {
  inherits(x, "state_spec")
}

#' Names of parameters reported as trajectories
#'
#' Parameters made with `trajectory = TRUE` in [make_param()], and those with
#' a time-varying state, are reported over time. Their sampled levels are left
#' out of scalar summaries.
#'
#' @param stan_data The stan data list, as returned by [create_stan_params()]
#'   (or the `args` of a fit).
#' @return A character vector of parameter names.
#' @keywords internal
trajectory_param_names <- function(stan_data) {
  ids <- param_ids(stan_data)
  names(ids)[ids > 0 & ids %in% stan_data$trajectory_param_id]
}

#' Stan ids of all parameters
#'
#' @inheritParams trajectory_param_names
#' @return An integer vector of parameter ids (0 for unused parameters), named
#'   by parameter.
#' @keywords internal
param_ids <- function(stan_data) {
  id_vars <- grep("^param_id_", names(stan_data), value = TRUE)
  ids <- vapply(id_vars, function(v) {
    id <- stan_data[[v]]
    if (is.null(id) || is.na(id)) 0L else as.integer(id)
  }, integer(1))
  names(ids) <- sub("^param_id_", "", id_vars)
  ids
}

#' Extract the trajectories of parameters that vary over time
#'
#' The model saves the trajectories of all states stacked in `states`. Rt and
#' the back-calculation scaling are extracted with their own names, so this
#' covers the other parameters, which vary over the observed window and
#' forecast horizon.
#'
#' @param samples Extracted stan model (using [rstan::extract()]).
#' @param args The stan data list of the fit.
#' @param dates The dates of the observed window and forecast horizon.
#' @return A named list of `<data.table>`s as returned by
#'   [extract_latent_state()], one per parameter.
#' @keywords internal
extract_varying_params <- function(samples, args, dates) {
  ids <- param_ids(args)
  state_names <- names(ids)[match(args$state_param_id, ids)]
  ends <- cumsum(args$state_length)
  out <- list()
  for (s in which(!state_names %in% c("R", "I"))) {
    trajectory <- samples$states[
      , (ends[s] - args$state_length[s] + 1):ends[s], drop = FALSE
    ]
    out[[state_names[s]]] <- extract_latent_state(
      "x", list(x = trajectory), dates
    )
  }
  out
}

#' Components of the time-varying states
#'
#' Components are stacked by state, and within each type (random walk or
#' Gaussian process) in the same order, so the ids of their first
#' hyperparameters give their order across types.
#'
#' @inheritParams trajectory_param_names
#' @return A `<data.table>` with one row per component in stacked order:
#'   `type` (`"rw"` or `"gp"`), `index`, its position among the components of
#'   its type, and `param`, the name of the parameter that varies.
#' @keywords internal
state_components <- function(stan_data) {
  n_rw <- stan_data$n_rw_components %||% 0L
  n_gp <- stan_data$n_gp_components %||% 0L
  first_id <- c(integer(0), stan_data$rw_sd_id, stan_data$gp_alpha_id)
  ord <- order(first_id)
  ids <- param_ids(stan_data)
  data.table(
    type = rep(c("rw", "gp"), c(n_rw, n_gp))[ord],
    index = c(seq_len(n_rw), seq_len(n_gp))[ord],
    param = names(ids)[match(
      rep(stan_data$state_param_id, stan_data$state_comp_n), ids
    )]
  )
}

#' Hyperparameters of the time-varying states
#'
#' @inheritParams trajectory_param_names
#' @return A `<data.table>` with one row per hyperparameter: `id`, its
#'   parameter id; `variable`, `bp_sd` for the step size of a random walk and
#'   `alpha` and `rho` for the magnitude and lengthscale of a Gaussian
#'   process; and `strat`, the name of the parameter whose state it belongs
#'   to.
#' @keywords internal
state_hyper_params <- function(stan_data) {
  comps <- state_components(stan_data)
  if (nrow(comps) == 0) {
    return(data.table(id = integer(0), variable = character(0),
                      strat = character(0)))
  }
  rw <- comps[type == "rw"]
  gp <- comps[type == "gp"]
  rbind(
    rw[, .(id = stan_data$rw_sd_id[index], variable = "bp_sd", strat = param)],
    gp[, .(id = stan_data$gp_alpha_id[index], variable = "alpha",
           strat = param)],
    gp[, .(id = stan_data$gp_rho_id[index], variable = "rho", strat = param)]
  )
}
