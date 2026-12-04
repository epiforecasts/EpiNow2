#' Construct the internal specification of a time-varying state
#'
#' A state is a parameter that varies over time. Its trajectory is a level
#' plus the sum of its components, on the link scale. The prior of the state
#' applies either to the level (`"mean"`) or to the initial value of the
#' trajectory (`"initial"`).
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
#' A random walk acts on first differences: it steps at each knot.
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
#' The model reports these parameters as trajectories over time (see the
#' `trajectory` argument of [make_param()]), so their sampled levels are not
#' reported as scalars.
#'
#' @param stan_data The stan data list, as returned by [create_stan_params()]
#'   (or stored in a fit's `args`).
#' @return A character vector of parameter names.
#' @keywords internal
trajectory_param_names <- function(stan_data) {
  id_vars <- grep("^param_id_", names(stan_data), value = TRUE)
  ids <- vapply(id_vars, function(v) {
    id <- stan_data[[v]]
    if (is.null(id) || is.na(id)) 0L else as.integer(id)
  }, integer(1))
  sub("^param_id_", "", id_vars)[
    ids > 0 & ids %in% stan_data$trajectory_param_id
  ]
}
