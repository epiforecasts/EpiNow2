test_that("create_initial_conditions draws state parameters from priors", {
  state <- new_state(
    LogNormal(mean = 2, sd = 1, max = 10), prior_on = "initial",
    components = list(gp_component(gp_opts(), TRUE), rw_component(c(5, 10)))
  )
  params <- list(
    make_param("R", state, lower_bound = 0, trajectory = TRUE),
    make_param("fraction_observed", Fixed(1))
  )
  stan_data <- c(
    create_stan_params(params, seeding_time = 7, t = 44, horizon = 7),
    list(
      delay_n_p = 0, delay_np_est_length = 0, estimate_r = 1, week_effect = 0,
      seeding_time = 7, t = 44, horizon = 7
    )
  )
  init <- create_initial_conditions(stan_data, params)()
  # the level of R, then the GP magnitude and lengthscale and the step sd
  expect_length(init$params, 4)
  expect_true(all(init$params >= 0 & init$params <= stan_data$params_upper))
  expect_length(init$state_rw_steps, 2)
  expect_length(init$state_gp_eta, stan_data$gp_M)
})

test_that("create_initial_conditions starts the centred GP coefficients at zero", {
  stan_data <- list(
    delay_n_p = 0, delay_np_est_length = 0, estimate_r = 0, week_effect = 0,
    n_params_variable = 0L, params_lower = array(numeric(0)),
    params_upper = array(numeric(0)), gp_M = c(4L, 3L), gp_kernel = c(2L, 1L)
  )
  eta <- create_initial_conditions(stan_data, params = list())()$state_gp_eta
  expect_length(eta, 10)
  # the fundamental-frequency coefficients are on the spectral-density scale
  # (see gaussian_process.stan), so they start at their prior mean: the first
  # coefficient of each GP and the sine coefficient of the periodic one
  expect_identical(as.vector(eta[c(1, 5, 8)]), rep(0, 3))
  expect_true(all(eta[-c(1, 5, 8)] != 0))
})

test_that("create_initial_conditions gives an empty params when none are variable", {
  base <- list(
    delay_n_p = 0, delay_np_est_length = 0, fixed = 1, estimate_r = 0,
    bp_n = 0, week_effect = 0, n_params_variable = 0L,
    params_lower = array(numeric(0)), params_upper = array(numeric(0))
  )
  stan_data <- base
  init <- create_initial_conditions(stan_data, params = list())
  expect_length(init()$params, 0)
})

test_that("create_initial_conditions handles data without infection model fields", {
  base <- list(
    delay_n_p = 0, delay_np_est_length = 0, n_params_variable = 1L,
    params_lower = array(0), params_upper = array(10)
  )
  params <- list(
    make_param("alpha", Normal(mean = 0, sd = 0.5, max = 10), lower_bound = 0)
  )
  dummies <- list(estimate_r = 0, fixed = 1, bp_n = 0, week_effect = 0)
  set.seed(1)
  without <- create_initial_conditions(base, params)()
  set.seed(1)
  with_dummies <- create_initial_conditions(c(base, dummies), params)()
  expect_identical(without, with_dummies)
  expect_length(without$initial_infections, 0)
  expect_length(without$state_gp_eta, 0)
  expect_length(without$state_rw_steps, 0)
  expect_null(without$day_of_week_simplex)
})
