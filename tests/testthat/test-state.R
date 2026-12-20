gp <- function(diff = FALSE, ...) gp_component(gp_opts(...), diff = diff)
state_params <- function(name, state) {
  as_trajectory(list(make_param(name, state, lower_bound = 0)), name)
}
# 30 observed days after 7 days of seeding, and a 7-day horizon
stan_params <- function(params) {
  create_stan_params(params, seeding_time = 7, t = 44, horizon = 7)
}

test_that("new_state builds a state specification", {
  spec <- new_state(
    LogNormal(mean = 1, sd = 0.5), prior_on = "initial",
    components = list(gp(diff = TRUE))
  )
  expect_s3_class(spec, "state_spec")
  expect_true(is_state_spec(spec))
  expect_identical(spec$prior_on, "initial")
  expect_identical(spec$link, "log")
  expect_identical(spec$future, "latest")
  expect_length(spec$components, 1)
  expect_false(is_state_spec(LogNormal(mean = 1, sd = 0.5)))
  expect_error(new_state(Normal(1, 1), prior_on = "init"), "prior_on")
})

test_that("gp_component and rw_component build components", {
  g <- gp(diff = TRUE, kernel = "se")
  expect_identical(g$type, "gp")
  expect_identical(g$diff, 1L)
  expect_identical(g$gp$kernel, "se")
  r <- rw_component(c(20, 5, 45))
  expect_identical(r$type, "rw")
  expect_identical(r$diff, 1L)
  expect_identical(r$knots, c(5L, 20L, 45L))
  expect_s3_class(r$sd, "dist_spec")
  expect_error(rw_component(0), "Element 1 is not >= 1")
})

test_that("create_stan_params emits random walk state data", {
  out <- stan_params(state_params(
    "R", new_state(
      Normal(0.5, 0.1), components = list(rw_component(c(5L, 15L, 40L)))
    )
  ))
  expect_identical(out$n_states, 1L)
  expect_identical(out$state_param_id, array(1L))
  expect_identical(out$state_link, array(0L))
  expect_identical(out$state_comp_n, array(1L))
  expect_identical(out$comp_diff, array(1L))
  expect_identical(out$n_rw_components, 1L)
  expect_identical(out$n_gp_components, 0L)
  # the knot after the free window (30 days) is dropped
  expect_identical(out$rw_knots_n, array(2L))
  # the state is constant from each knot: one segment per walk level
  expect_identical(out$state_seg_n, array(3L))
  expect_identical(out$state_seg, array(findInterval(1:37, c(1L, 5L, 15L))))
  expect_identical(out$comp_seg_value, array(1:3))
  # the step sd is a parameter of its own, after the level
  expect_identical(out$rw_sd_id, array(2L))
  expect_identical(state_hyper_params(out)$variable, "bp_sd")
  expect_identical(as.integer(out$prior_dist), c(2L, 2L))
  expect_equal(as.numeric(out$prior_dist_params), c(0.5, 0.1, 0, 0.1))
})

test_that("create_stan_params emits Gaussian process state data", {
  out <- stan_params(state_params(
    "R", new_state(Normal(0.5, 0.1), components = list(gp(diff = TRUE)))
  ))
  expect_identical(out$n_gp_components, 1L)
  expect_identical(out$gp_kernel, array(2L)) # matern default
  expect_identical(out$gp_n_free, array(30L))
  expect_identical(out$gp_diff, array(1L))
  # magnitude and lengthscale are parameters of their own, after the level
  expect_identical(out$gp_alpha_id, array(2L))
  expect_identical(out$gp_rho_id, array(3L))
  expect_identical(state_hyper_params(out)$variable, c("alpha", "rho"))
})

test_that("create_stan_params emits the link of each state", {
  out <- stan_params(state_params(
    "R", new_state(
      Fixed(0), link = "identity", components = list(gp(diff = FALSE))
    )
  ))
  expect_identical(out$state_link, array(1L))
})

test_that("create_stan_params emits a composed GP and random walk state", {
  out <- stan_params(state_params(
    "R", new_state(
      LogNormal(1, 1), prior_on = "initial",
      components = list(gp(diff = TRUE), rw_component(c(7L, 14L)))
    )
  ))
  expect_identical(out$n_components, 2L)
  expect_identical(out$state_comp_n, array(2L))
  expect_identical(out$comp_diff, array(c(1L, 1L)))
  # a segment at every time point; GP values follow the three walk levels
  expect_identical(
    out$comp_seg_value,
    array(c(3L + 1:30, 1L + findInterval(1:30, c(7L, 14L))))
  )
  expect_identical(out$state_prior_on, array(1L))
  expect_identical(c(out$gp_alpha_id, out$gp_rho_id, out$rw_sd_id), 2:4)
})

test_that("create_stan_params sets the windows from the future setting", {
  window <- function(future, name = "R") {
    out <- stan_params(state_params(name, new_state(
      LogNormal(mean = 1, sd = 0.5), components = list(gp(diff = TRUE)),
      future = future
    )))
    c(out$state_length, out$gp_n_free, out$state_n_centre)
  }
  # 37 days after seeding, of which 30 observed
  expect_identical(window("latest"), c(37L, 30L, 30L))
  expect_identical(window("project"), c(37L, 37L, 30L))
  # "estimate" holds the state from a seeding time before the end of the data
  expect_identical(window("estimate"), c(37L, 23L, 23L))
  expect_identical(window(-3L), c(37L, 27L, 27L))
  # latent infections also span the seeding period
  expect_identical(window("project", "I"), c(44L, 44L, 37L))
})

test_that("create_stan_params places the prior and differencing separately", {
  for (prior_on in c("mean", "initial")) {
    for (diff in c(FALSE, TRUE)) {
      out <- stan_params(state_params(
        "R", new_state(
          Normal(0.4, 0.05), prior_on = prior_on,
          components = list(gp(diff = diff))
        )
      ))
      initial <- prior_on == "initial"
      expect_identical(out$state_prior_on, array(as.integer(initial)))
      expect_identical(out$comp_diff, array(as.integer(diff)))
      expect_identical(out$gp_diff, array(as.integer(diff)))
      # with prior_on = "initial" the prior applies to the initial value
      expect_equal(as.numeric(out$prior_dist_params[1:2]), c(0.4, 0.05))
      expect_identical(
        as.integer(out$params_skip_state_init_prior),
        c(as.integer(initial), 0L, 0L)
      )
    }
  }
})

test_that("create_stan_params accepts fixed state hyperparameters", {
  out <- stan_params(state_params(
    "R", new_state(
      Normal(0.5, 0.1), components = list(rw_component(5, sd = Fixed(0.1)))
    )
  ))
  expect_identical(out$n_params_fixed, 1L)
  expect_identical(out$params_fixed_lookup[out$rw_sd_id], 1L)
})

test_that("create_stan_params errors for fixed states or no time span", {
  # a model that gives no time span cannot have a state
  expect_error(
    create_stan_params(list(make_param(
      "fraction_observed",
      new_state(Normal(0.5, 0.1), components = list(rw_component(5))),
      lower_bound = 0
    ))),
    "cannot vary over time in this model"
  )
  expect_error(
    stan_params(state_params("R", new_state(
      Fixed(0.4), prior_on = "initial", components = list(gp(diff = TRUE))
    ))),
    "cannot be fixed"
  )
})

test_that("create_stan_params reports a parameter with a state over time", {
  varying <- function(dist) {
    make_param("fraction_observed", dist, lower_bound = 0)
  }
  state <- new_state(Normal(0.5, 0.1), components = list(rw_component(5)))
  out <- stan_params(list(varying(state)))
  expect_identical(out$state_param_id, array(1L))
  expect_identical(trajectory_param_names(out), "fraction_observed")
  # without a state it stays a scalar
  out <- stan_params(list(varying(Normal(0.5, 0.1))))
  expect_identical(out$n_states, 0L)
  expect_identical(trajectory_param_names(out), character(0))
})

test_that("state_hyper_params labels hyperparameters by their state", {
  obs_state <- function(name, components) {
    make_param(
      name, new_state(Normal(0.5, 0.1), components = components),
      lower_bound = 0
    )
  }
  params <- c(
    state_params("R", new_state(Normal(1, 0.1), components = list(gp()))),
    list(
      obs_state("fraction_observed", list(rw_component(5))),
      obs_state("reporting_overdispersion", list(rw_component(10), gp()))
    )
  )
  out <- stan_params(params)
  # hyperparameters are reached through their components, not by name
  expect_false(any(c("param_id_bp_sd", "param_id_alpha") %in% names(out)))
  hyper <- state_hyper_params(out)
  expect_identical(hyper$id, as.integer(c(
    out$rw_sd_id, out$gp_alpha_id, out$gp_rho_id
  )))
  expect_identical(hyper$variable, rep(c("bp_sd", "alpha", "rho"), each = 2))
  expect_identical(hyper$strat, c(
    "fraction_observed", "reporting_overdispersion",
    rep(c("R", "reporting_overdispersion"), 2)
  ))
})

test_that("create_stan_params is a no-op without states", {
  out <- create_stan_params(state_params("R", Normal(0.5, 0.1)))
  expect_identical(out$n_states, 0L)
  expect_identical(out$n_rw_components, 0L)
  expect_identical(out$n_gp_components, 0L)
  expect_identical(out$trajectory_param_id, array(1L))
})

test_that("state_segments splits a state where it is constant", {
  span <- list(length = 8L, n_free = 6L, n_centre = 6L)
  rw_only <- state_segments(list(rw_component(c(3L, 5L, 7L))), span)
  expect_identical(rw_only$start, c(1L, 3L, 5L))
  expect_identical(rw_only$seg, c(1L, 1L, 2L, 2L, 3L, 3L, 3L, 3L))
  with_gp <- state_segments(
    list(gp_component(gp_opts(), diff = FALSE), rw_component(3L)), span
  )
  expect_identical(with_gp$start, 1:6)
  expect_identical(with_gp$seg, c(1:6, 6L, 6L))
})

test_that("random walk levels match the breakpoint index of rw = 7", {
  out <- stan_params(state_params(
    "R", new_state(
      Normal(0.5, 0.1), components = list(rw_component(seq(7L, 28L, 7L)))
    )
  ))
  # level index floor(i / rw) + 1 at each observed day
  expect_identical(
    as.integer(out$comp_seg_value[out$state_seg[1:30]]),
    as.integer(floor(seq_len(30) / 7) + 1)
  )
})

test_that("random walk levels point into the stacked levels of all walks", {
  out <- stan_params(state_params(
    "R", new_state(
      Normal(0.5, 0.1),
      components = list(rw_component(c(5L, 15L)), rw_component(10L))
    )
  ))
  # segments start at 1 and at every knot; levels 4 and 5 are the second walk
  expect_identical(out$state_seg_n, array(4L))
  expect_identical(
    out$comp_seg_value, array(c(1L, 2L, 2L, 3L, 4L, 4L, 5L, 5L))
  )
})

test_that("breakpoints after the state is held add no random walk steps", {
  # 30 observed days and a 7-day horizon after seeding, steps on days 5 and 26
  breakpoints <- rep(0, 37)
  breakpoints[c(5, 26)] <- 1
  n_steps <- function(future) {
    spec <- rt_state_spec(rt_opts(future = future), NULL, breakpoints)
    stan_params(state_params("R", spec))$n_rw_knots
  }
  expect_identical(n_steps("project"), 2L)
  # held from day 22: the step on day 26 is dropped
  expect_identical(n_steps(-8L), 1L)
  # held before the first observed day: Rt is constant throughout
  expect_identical(n_steps(-40L), 0L)
})
