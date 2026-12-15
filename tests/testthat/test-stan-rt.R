skip_on_cran()
skip_on_os("windows")

# Helper function for R_to_r tests
# Calculates negative moment generating function for verification.
neg_MGF <- function(r, pmf) {
  n <- length(pmf)
  sum(pmf * exp(-r * (0:(n - 1))))
}

test_that("R_to_r_newton_step_stan in the reference gives a finite step", {
  pmf <- discretised_pmf(c(4, 2), 10, 2, 0)
  step <- R_to_r_newton_step_stan(1.5, 0.1, pmf)
  expect_type(step, "double")
  expect_length(step, 1)
  expect_true(is.finite(step))
})

test_that("R_to_r correctly handles R = 1", {
  pmf <- discretised_pmf(c(4, 2), 10, 2, 0)
  gt_rev_pmf <- rev(pmf)
  r <- R_to_r(1.0, gt_rev_pmf, 1e-6)
  expect_equal(r, 0.0, tolerance = 1e-5)
})

test_that("R_to_r gives positive r for R > 1", {
  pmf <- discretised_pmf(c(4, 2), 10, 2, 0)
  gt_rev_pmf <- rev(pmf)
  r <- R_to_r(1.5, gt_rev_pmf, 1e-6)
  expect_gt(r, 0)
})

test_that("R_to_r gives negative r for R < 1", {
  pmf <- discretised_pmf(c(4, 2), 10, 2, 0)
  gt_rev_pmf <- rev(pmf)
  r <- R_to_r(0.8, gt_rev_pmf, 1e-6)
  expect_lt(r, 0)
})

test_that("R_to_r round trip is consistent", {
  test_Rs <- c(0.5, 0.8, 1.0, 1.2, 1.5, 2.0)
  test_pmfs <- list(
    short = discretised_pmf(c(2, 1), 8, 2, 0),
    medium = discretised_pmf(c(4, 2), 10, 2, 0),
    long = discretised_pmf(c(6, 3), 15, 2, 0)
  )
  for (pmf in test_pmfs) {
    gt_rev_pmf <- rev(pmf)
    for (R_test in test_Rs) {
      r <- R_to_r(R_test, gt_rev_pmf, 1e-6)
      R_recovered <- 1 / neg_MGF(r, pmf)
      expect_equal(R_recovered, R_test, tolerance = 1e-5)
    }
  }
})

test_that("R_to_r works with different generation time distributions", {
  pmf_short <- discretised_pmf(c(2, 1), 8, 2, 0)
  gt_rev_pmf_short <- rev(pmf_short)
  r_short <- R_to_r(1.5, gt_rev_pmf_short, 1e-6)
  expect_true(is.finite(r_short))
  pmf_long <- discretised_pmf(c(6, 3), 15, 2, 0)
  gt_rev_pmf_long <- rev(pmf_long)
  r_long <- R_to_r(1.5, gt_rev_pmf_long, 1e-6)
  expect_true(is.finite(r_long))
  expect_gt(r_short, r_long)
})

test_that("R_to_r respects tolerance parameter", {
  pmf <- discretised_pmf(c(4, 2), 10, 2, 0)
  gt_rev_pmf <- rev(pmf)
  R_true <- 1.5
  r_tight <- R_to_r(R_true, gt_rev_pmf, 1e-8)
  r_loose <- R_to_r(R_true, gt_rev_pmf, 1e-4)
  R_recovered_tight <- 1 / neg_MGF(r_tight, pmf)
  R_recovered_loose <- 1 / neg_MGF(r_loose, pmf)
  error_tight <- abs(R_recovered_tight - R_true)
  error_loose <- abs(R_recovered_loose - R_true)
  expect_lt(error_tight, error_loose)
})

# Cases for comparing the C++ R_to_r() with the pure Stan reference: R near
# zero, below, near and above one, a large R, generation times of length one
# and two, short and long generation times, and one with a long tail.
rt_pmfs <- list(
  one = 1,
  one_day = c(1, 0),
  two = c(0.95, 0.05),
  short = rev(discretised_pmf(c(2, 1), 8, 2, 0)),
  medium = rev(discretised_pmf(c(4, 2), 15, 2, 0)),
  long = rev(discretised_pmf(c(4, 0.4), 30, 2, 0)),
  tail = rev(discretised_pmf(c(1.5, 0.2), 60, 2, 0))
)
rt_cases <- expand.grid(
  R = c(1e-10, 1e-4, 0.01, 0.1, 0.5, 0.9, 1, 1.01, 1.5, 2, 3, 5),
  gt = names(rt_pmfs),
  abs_tol = c(1e-3, 1e-8),
  stringsAsFactors = FALSE
)

test_that("R_to_r matches the pure Stan implementation", {
  for (i in seq_len(nrow(rt_cases))) {
    case <- rt_cases[i, ]
    gt <- rt_pmfs[[case$gt]]
    expect_equal(
      R_to_r(case$R, gt, case$abs_tol),
      R_to_r_stan(case$R, gt, case$abs_tol),
      tolerance = 1e-12
    )
  }
})

test_that("R_to_r is exact for a one-day generation time", {
  expect_equal(R_to_r(2, c(1, 0), 1e-8), log(2), tolerance = 1e-12)
})

test_that("R_to_r returns NaN when all generation time mass is at zero", {
  expect_true(is.nan(R_to_r(1.5, 1, 1e-3)))
  expect_true(is.nan(R_to_r(0.5, c(0, 1), 1e-3)))
})

# The Euler-Lotka equation R sum_k p_k exp(-r k) = 1 is solved by the growth
# rate r, with p the reverse of gt_rev_pmf. Its left-hand side minus one is
# decreasing in r.
euler_lotka <- function(r, R, gt_rev_pmf) {
  R * neg_MGF(r, rev(gt_rev_pmf)) - 1
}
# Generation times with mass away from zero, where r is defined
rt_cases_finite <- rt_cases[rt_cases$gt != "one", ]

test_that("R_to_r solves the Euler-Lotka equation to the tolerance", {
  for (i in seq_len(nrow(rt_cases_finite))) {
    case <- rt_cases_finite[i, ]
    gt <- rt_pmfs[[case$gt]]
    tol <- case$abs_tol
    r <- R_to_r(case$R, gt, tol)
    # The root lies within the tolerance of r
    expect_gte(euler_lotka(r - tol, case$R, gt), 0)
    expect_lte(euler_lotka(r + tol, case$R, gt), 0)
    if (tol == 1e-8) {
      expect_lt(abs(euler_lotka(r, case$R, gt)), 1e-8)
    }
  }
})

test_that("R_to_r gives r = 0 for R = 1 and the sign of R - 1 otherwise", {
  for (i in seq_len(nrow(rt_cases_finite))) {
    case <- rt_cases_finite[i, ]
    r <- R_to_r(case$R, rt_pmfs[[case$gt]], case$abs_tol)
    if (case$R == 1) {
      expect_equal(r, 0)
    } else {
      expect_identical(sign(r), sign(case$R - 1))
    }
  }
})

test_that("R_to_r gives r = log(R) for a one-day generation time", {
  Rs <- c(0.2, 0.5, 0.9, 1.01, 1.5, 2, 5)
  for (R in Rs) {
    expect_equal(R_to_r(R, c(1, 0), 1e-8), log(R), tolerance = 1e-12)
    expect_equal(R_to_r(R, c(0, 0, 1, 0), 1e-8), log(R), tolerance = 1e-12)
  }
})

test_that("R_to_r is finite for small R with zero mass after the support", {
  # All mass on day one: the root is log(R)
  gt <- rev(c(0, 1, rep(0, 40)))
  expect_equal(R_to_r(1e-10, gt, 1e-8), log(1e-10), tolerance = 1e-12)
  # Mass on days one and two: exp(-r) solves x^2 + x = 2 / R
  gt <- rev(c(0, 0.5, 0.5, rep(0, 197)))
  for (R in c(1e-6, 1e-4)) {
    root <- -log((sqrt(1 + 8 / R) - 1) / 2)
    expect_equal(R_to_r(R, gt, 1e-8), root, tolerance = 1e-10)
  }
})

test_that("Stan R_to_r is finite for small R with zero mass after the support", {
  gt <- rev(c(0, 1, rep(0, 40)))
  expect_equal(R_to_r_stan(1e-10, gt, 1e-8), log(1e-10), tolerance = 1e-12)
  gt <- rev(c(0, 0.5, 0.5, rep(0, 197)))
  for (R in c(1e-6, 1e-4)) {
    root <- -log((sqrt(1 + 8 / R) - 1) / 2)
    expect_equal(R_to_r_stan(R, gt, 1e-8), root, tolerance = 1e-10)
  }
})

test_that("R_to_r gradient is finite for small R with zero mass as vars", {
  skip_if_not_installed("rstan")
  model <- stan_test_model("rt_gradient_zero.stan")
  grad_at <- function(gt, R) {
    data <- list(G = length(gt), R = R, gt_data = gt, abs_tol = 1e-8)
    fit <- suppressMessages(rstan::sampling(model, data = data, chains = 0))
    rstan::grad_log_prob(fit, 0)
  }
  # Scaling the PMF by exp(s) scales R, so the gradient does not depend on
  # the zeros after the support, whose exp(-r k) overflows at G = 200
  for (R in c(1e-6, 1e-4)) {
    short <- grad_at(c(0.5, 0.5, 0), R)
    padded <- grad_at(rev(c(0, 0.5, 0.5, rep(0, 197))), R)
    expect_true(is.finite(padded))
    expect_equal(as.vector(padded), as.vector(short), tolerance = 1e-8)
  }
})

test_that("R_to_r is increasing in R", {
  Rs <- seq(0.3, 5, by = 0.1)
  for (gt in rt_pmfs[names(rt_pmfs) != "one"]) {
    r <- vapply(Rs, R_to_r, numeric(1), gt_rev_pmf = gt, abs_tol = 1e-8)
    expect_true(all(diff(r) > 0))
  }
})

test_that("R_to_r gradients match the pure Stan implementation", {
  skip_if_not_installed("rstan")
  model <- stan_test_model("rt_gradient.stan")
  params <- list(c(R = 1, gt = 1), c(R = 1, gt = 0), c(R = 0, gt = 1))
  # Generation times with mass away from zero, where the gradient is finite
  cases <- rt_cases[rt_cases$gt != "one", ]
  set.seed(123)
  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]
    gt <- rt_pmfs[[case$gt]]
    data <- list(
      G = length(gt), R_data = case$R, gt_data = as.array(gt),
      abs_tol = case$abs_tol, w = rnorm(1)
    )
    for (p in params) {
      data$R_param <- p[["R"]]
      data$gt_param <- p[["gt"]]
      fits <- lapply(c(cpp = 1, stan = 0), function(use_cpp) {
        data$use_cpp <- use_cpp
        suppressMessages(rstan::sampling(model, data = data, chains = 0))
      })
      # Log-scale parameters near the data values keep each case's regime
      R <- case$R * exp(rnorm(1, sd = 0.01))
      gt_par <- pmax(gt, 1e-10) * exp(rnorm(length(gt), sd = 0.01))
      upars <- c(if (p[["R"]]) log(R), if (p[["gt"]]) log(gt_par))
      R <- if (p[["R"]]) R else case$R
      gt_par <- if (p[["gt"]]) gt_par else gt
      lp <- rstan::log_prob(fits$cpp, upars)
      expect_equal(lp, rstan::log_prob(fits$stan, upars), tolerance = 1e-10)
      # The C++ gradient differentiates the Newton steps the solver takes,
      # as autodiff does through the Stan version, so it is the gradient of
      # the value returned at any tolerance
      grad <- rstan::grad_log_prob(fits$cpp, upars)
      expect_equal(
        as.vector(grad),
        as.vector(rstan::grad_log_prob(fits$stan, upars)),
        tolerance = 1e-8
      )
      h <- 1e-5
      fd <- vapply(seq_along(upars), function(j) {
        e <- h * (seq_along(upars) == j)
        (rstan::log_prob(fits$cpp, upars + e) -
          rstan::log_prob(fits$cpp, upars - e)) / (2 * h)
      }, numeric(1))
      expect_equal(as.vector(grad), fd, tolerance = 1e-6)
    }
  }
})
