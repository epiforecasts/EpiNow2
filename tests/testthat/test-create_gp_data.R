# Stan data of a Gaussian process on Rt over the 23 days after seeding,
# varying over the whole horizon; on first differences it has 22 points
create_gp_data <- function(gp = gp_opts(), diff = TRUE, future = "project",
                           name = "R", t = 30) {
  state <- new_state(
    LogNormal(mean = 1, sd = 0.5),
    components = list(gp_component(gp, diff)), future = future
  )
  data <- create_stan_params(
    list(make_param(name, state, lower_bound = 0, trajectory = TRUE)),
    seeding_time = 7, t = t, horizon = 7
  )
  lapply(data, function(x) if (is.array(x)) as.vector(x) else x)
}

# Truncated quantiles of the default lengthscale prior
default_ls_quantiles <- function(probs = c(0.05, 0.95)) {
  pars <- get_parameters(LogNormal(mean = 21, sd = 7))
  p_max <- plnorm(60, pars$meanlog, pars$sdlog)
  qlnorm(probs * p_max, pars$meanlog, pars$sdlog)
}

test_that("create_gp_data sets correct gp_type and nu for different kernels", {
  gp_data <- create_gp_data(gp_opts(kernel = "se"))
  expect_equal(gp_data$gp_kernel, 0)
  expect_equal(gp_data$gp_nu, Inf)

  gp_data <- create_gp_data(gp_opts(kernel = "periodic"))
  expect_equal(gp_data$gp_kernel, 1)
  expect_equal(gp_data$gp_nu, 3 / 2) # Default Matern order
  expect_equal(gp_data$gp_w0, 1.0)

  gp_data <- create_gp_data(gp_opts(kernel = "ou"))
  expect_equal(gp_data$gp_kernel, 2)
  expect_equal(gp_data$gp_nu, 1 / 2)
})

test_that("gp_noise_terms matches the Stan noise dimensions", {
  expect_equal(gp_noise_terms(create_gp_data()), 22)
  expect_equal(gp_noise_terms(create_gp_data(diff = FALSE)), 23)
  expect_equal(gp_noise_terms(create_gp_data(future = 2)), 17)
  # latent infections span the seeding period as well
  expect_equal(gp_noise_terms(create_gp_data(diff = FALSE, name = "I")), 30)
})

test_that("create_gp_data chooses L and M from the lengthscale prior", {
  gp_data <- create_gp_data(gp_opts())
  S <- (22 - 1) / 2
  q <- default_ls_quantiles()
  expected_L <- max(1.2, 4.5 * q[2] / S)
  expect_equal(gp_data$gp_boundary_scale, expected_L)
  expect_equal(gp_data$gp_M, ceiling(3.42 * expected_L * S / q[1]))
})

test_that("create_gp_data uses kernel-specific constants", {
  S <- (22 - 1) / 2
  q <- default_ls_quantiles()
  se <- create_gp_data(gp_opts(kernel = "se"))
  expect_equal(se$gp_boundary_scale, max(1.2, 3.2 * q[2] / S))
  expect_equal(se$gp_M, ceiling(1.75 * se$gp_boundary_scale * S / q[1]))
  m52 <- create_gp_data(gp_opts(matern_order = 5 / 2))
  expect_equal(m52$gp_boundary_scale, max(1.2, 4.1 * q[2] / S))
  expect_equal(m52$gp_M, ceiling(2.65 * m52$gp_boundary_scale * S / q[1]))
  # Matern 1/2 (equivalently "ou") has its own derived m_factor, not the
  # Matern 3/2 fallback used for other orders the paper does not cover
  ou <- create_gp_data(gp_opts(kernel = "ou"))
  expect_equal(ou$gp_boundary_scale, max(1.2, 4.5 * q[2] / S))
  expect_equal(ou$gp_M, ceiling(8.6 * ou$gp_boundary_scale * S / q[1]))
})

test_that("create_gp_data enforces a minimum boundary factor of 1.2", {
  gp_data <- create_gp_data(
    gp_opts(ls = LogNormal(mean = 3, sd = 0.5)), t = 300
  )
  expect_equal(gp_data$gp_boundary_scale, 1.2)
})

test_that("create_gp_data respects user-specified basis_prop and boundary_scale", {
  gp_data <- create_gp_data(
    gp_opts(basis_prop = 0.2, boundary_scale = 1.5)
  )
  expect_equal(gp_data$gp_boundary_scale, 1.5)
  expect_equal(gp_data$gp_M, ceiling(22 * 0.2))

  # a user boundary is used when choosing the number of basis functions
  gp_data <- create_gp_data(gp_opts(boundary_scale = 3))
  expect_equal(gp_data$gp_boundary_scale, 3)
  expect_equal(
    gp_data$gp_M, ceiling(3.42 * 3 * 10.5 / default_ls_quantiles()[1])
  )
})

test_that("create_gp_data chooses M for the periodic kernel from the prior", {
  gp_data <- create_gp_data(gp_opts(kernel = "periodic"))
  expect_equal(gp_data$gp_M, ceiling(3.72 * 10.5 / default_ls_quantiles()[1]))
  gp_data <- create_gp_data(
    gp_opts(kernel = "periodic", basis_prop = 0.2)
  )
  expect_equal(gp_data$gp_M, ceiling(22 * 0.2))
})

test_that("gp_ls_range has no upper limit for the periodic kernel", {
  stan_data <- create_gp_data(gp_opts(kernel = "periodic"))
  expect_equal(gp_ls_range(stan_data), c(3.72 * 10.5 / stan_data$gp_M, Inf))
})

test_that("create_gp_data correctly handles future_fixed", {
  gp_data <- create_gp_data(gp_opts(basis_prop = 0.2), future = 2)
  expect_equal(gp_data$gp_M, ceiling(17 * 0.2))
})

test_that("gp_ls_quantiles returns truncated quantiles of supported priors", {
  expect_equal(
    gp_ls_quantiles(LogNormal(mean = 21, sd = 7, max = 60)),
    default_ls_quantiles()
  )
  expect_equal(gp_ls_quantiles(Fixed(10)), c(10, 10))
  gamma_pars <- get_parameters(Gamma(mean = 21, sd = 7))
  expect_equal(
    gp_ls_quantiles(Gamma(mean = 21, sd = 7)),
    qgamma(c(0.05, 0.95), gamma_pars$shape, gamma_pars$rate)
  )
  p0 <- pnorm(0, 21, 7)
  expect_equal(
    gp_ls_quantiles(Normal(mean = 21, sd = 7)),
    qnorm(p0 + c(0.05, 0.95) * (1 - p0), 21, 7)
  )
  expect_equal(
    gp_ls_quantiles(Weibull(shape = 2, scale = 10)),
    qweibull(c(0.05, 0.95), shape = 2, scale = 10)
  )
})

test_that("gp_ls_quantiles errors for unsupported priors", {
  expect_error(
    gp_ls_quantiles(LogNormal(meanlog = Normal(3, 0.1), sdlog = 0.3)),
    "boundary_scale"
  )
  expect_error(
    gp_ls_quantiles(NonParametric(c(0.5, 0.5))),
    "boundary_scale"
  )
})

test_that("check_gp_lengthscale warns when the lengthscale is outside the approximation range", {
  stan_data <- create_gp_data(gp_opts())
  range <- gp_ls_range(stan_data)
  expect_silent(check_gp_lengthscale(rep(mean(range), 10), stan_data))
  expect_warning(
    check_gp_lengthscale(rep(range[1] / 2, 10), stan_data),
    "shorter"
  )
  expect_warning(
    check_gp_lengthscale(rep(range[2] * 2, 10), stan_data),
    "longer"
  )
})

test_that("check_gp_lengthscale is silent when the GP is not used", {
  stan_data <- list(n_gp_components = 0L)
  expect_silent(check_gp_lengthscale(rep(1e-3, 10), stan_data))
})

test_that("check_gp_lengthscale warns for short periodic lengthscales", {
  stan_data <- create_gp_data(gp_opts(kernel = "periodic"))
  range <- gp_ls_range(stan_data)
  expect_silent(check_gp_lengthscale(rep(range[1] * 10, 10), stan_data))
  expect_warning(
    check_gp_lengthscale(rep(range[1] / 2, 10), stan_data),
    "shorter"
  )
})

test_that("check_gp_fit checks the lengthscale column of the params samples", {
  stan_data <- create_gp_data(gp_opts())
  # rho (parameter 3) is the third estimated parameter
  stan_data$params_variable_lookup <- c(1, 2, 3)
  ls_range <- gp_ls_range(stan_data)
  params <- cbind(
    rep(ls_range[1] / 4, 10), rep(ls_range[2] * 4, 10), rep(mean(ls_range), 10)
  )
  local_mocked_bindings(
    extract_stan_samples = function(...) list(params = params)
  )
  expect_silent(check_gp_fit(list(), stan_data))
  params[, 3] <- ls_range[1] / 4
  expect_warning(check_gp_fit(list(), stan_data), "shorter")
})

test_that("check_gp_fit does not use deprecated functions", {
  stan_data <- create_gp_data(gp_opts(), default_data)
  stan_data$param_id_rho <- 1
  stan_data$params_variable_lookup <- 1
  local_mocked_bindings(
    extract_stan_samples = function(...) list(params = matrix(5, 10, 1)),
    check_gp_lengthscale = function(...) NULL
  )
  withr::local_options(lifecycle_verbosity = "error")
  expect_no_error(check_gp_fit(list(), stan_data))
})

test_that("check_gp_fit is silent when the lengthscale is fixed", {
  stan_data <- create_gp_data(gp_opts())
  stan_data$params_variable_lookup <- c(1, 2, 0)
  expect_silent(check_gp_fit(list(), stan_data))
})

test_that("gp_half_range returns the half-range of the GP time points", {
  expect_equal(gp_half_range(22), 10.5)
  expect_equal(gp_half_range(1), 0.5)
})

test_that("check_gp_fit is silent when the lengthscale index is out of range", {
  stan_data <- create_gp_data(gp_opts())
  stan_data$params_variable_lookup <- c(1, 2, 3)
  local_mocked_bindings(
    extract_stan_samples = function(...) list(params = matrix(1, 10, 2))
  )
  expect_silent(check_gp_fit(list(), stan_data))
})

test_that("check_gp_ls_prior errors for unsupported priors", {
  expect_invisible(check_gp_ls_prior(Gamma(mean = 21, sd = 7)))
  expect_silent(check_gp_ls_prior(Weibull(shape = 2, scale = 10)))
  expect_error(
    check_gp_ls_prior(NonParametric(c(0.5, 0.5))), "boundary_scale"
  )
})
