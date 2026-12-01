skip_on_cran()
skip_on_os("windows")

test_that("rw_levels stacks each walk's levels from zero", {
  levels <- rw_levels(c(0.5, -0.2, 0.1), c(2L, 1L))
  expect_equal(levels, c(0, 0.5, 0.3, 0, 0.1))
  expect_equal(rw_levels(numeric(0), 0L), 0)
})

test_that("a differenced gp_dev starts at zero and sums the increments", {
  noise <- c(0.1, -0.3, 0.2, 0.05, 0.4)
  dev <- gp_dev(n_free = 6, noise = noise, diff = 1)
  expect_length(dev, 6)
  expect_equal(dev[1], 0)
  expect_equal(diff(dev), noise)
})

test_that("a stationary gp_dev returns the noise unchanged", {
  noise <- c(0.1, -0.3, 0.2)
  expect_equal(gp_dev(n_free = 3, noise = noise, diff = 0), noise)
})

test_that("gp_noise_points has one fewer point for a differenced GP", {
  expect_equal(gp_noise_points(10, 0), 10)
  expect_equal(gp_noise_points(10, 1), 9)
})

test_that("gp_dev centring does not depend on the forecast horizon", {
  noise <- c(0.1, -0.3, 0.2, 0.05, 0.4, -0.1, 0.2)
  short <- gp_dev(n_free = 6, noise = noise[1:5], diff = 1)
  long <- gp_dev(n_free = 8, noise = noise, diff = 1)
  expect_equal(long[1:6], short)
  expect_equal(centring_shift(long, 4), centring_shift(short, 4))
})

test_that("centring_shift is the mean over the centring window", {
  dev <- c(0.5, -0.1, 0.3, 2, 4)
  expect_equal(centring_shift(dev, 3), mean(dev[1:3]))
})

test_that("assemble_state holds the last value beyond the free window", {
  dev <- seq(0, 0.9, by = 0.1)
  traj <- assemble_state(
    level = 1, dev = dev, shift = 0, link = 0, seg = c(1:10, rep(10L, 5))
  )
  expect_length(traj, 15)
  expect_equal(traj[1:10], exp(dev))
  expect_equal(traj[11:15], rep(traj[10], 5))
})

test_that("assemble_state subtracts the centring shift from the level", {
  dev <- c(0, 0.2, 0.5, 0.1)
  traj <- assemble_state(
    level = 2, dev = dev, shift = centring_shift(dev, 3), link = 0, seg = 1:4
  )
  expect_equal(log(traj), log(2) + dev - mean(dev[1:3]))
})

test_that("assemble_state spreads each run over its time points", {
  # a random walk with knots at 3 and 5: three runs, the last held
  dev <- c(0, 0.4, -0.1)
  traj <- assemble_state(
    level = 1.5, dev = dev, shift = 0.1, link = 0,
    seg = c(1L, 1L, 2L, 2L, 3L, 3L, 3L)
  )
  expect_equal(traj, 1.5 * exp(dev[c(1, 1, 2, 2, 3, 3, 3)] - 0.1))
})

test_that("gp_devs stacks each GP on its own padded basis", {
  # a differenced and a stationary GP with different windows and basis
  # sizes, whose bases are padded to the larger one
  nf <- c(10L, 8L)
  diff <- c(1L, 0L)
  m <- c(4L, 2L)
  L <- c(1.5, 2)
  alpha <- c(0.3, 0.2)
  rho <- c(2, 5)
  eta <- c(0.5, -1, 0.3, 0.8, -0.4, 1.2)
  ng <- nf - diff
  phi <- build_gp_bases(
    max_points = 10L, max_coef = 4L, gp_n_free = nf, gp_diff = diff,
    gp_n_coef = m, gp_M = m, gp_boundary_scale = L, gp_kernel = c(2L, 2L),
    gp_w0 = c(1, 1)
  )
  expected <- unlist(lapply(1:2, function(p) {
    noise <- update_gp(
      setup_gp(m[p], L[p], ng[p], 0, 1), m[p], L[p], alpha[p],
      rescale_gp_lengthscale(rho[p], ng[p]),
      eta[c(0, cumsum(m))[p] + seq_len(m[p])], 2, 1.5
    )
    gp_dev(nf[p], noise, diff[p])
  }))
  devs <- gp_devs(
    eta, alpha, rho, phi, gp_n_free = nf, gp_diff = diff, gp_n_coef = m,
    gp_M = m, gp_boundary_scale = L, gp_kernel = c(2L, 2L),
    gp_nu = c(1.5, 1.5)
  )
  expect_equal(devs, expected)
})

test_that("gp_devs halves M for the periodic kernel's doubled coefficients", {
  nf <- 10L
  m_base <- 3L
  eta <- rnorm(2 * m_base)
  phi <- build_gp_bases(
    max_points = nf, max_coef = 2L * m_base, gp_n_free = nf, gp_diff = 0L,
    gp_n_coef = 2L * m_base, gp_M = m_base, gp_boundary_scale = 1.5,
    gp_kernel = 1L, gp_w0 = 1
  )
  x <- seq_len(nf)
  x <- 2 * (x - mean(x)) / (max(x) - 1)
  expected <- update_gp(
    PHI_periodic(nf, m_base, 1, x), m_base, 1.5, 0.5,
    rescale_gp_lengthscale(2, nf), eta, 1, 0
  )
  devs <- gp_devs(
    eta, 0.5, 2, phi, gp_n_free = nf, gp_diff = 0L, gp_n_coef = 2L * m_base,
    gp_M = m_base, gp_boundary_scale = 1.5, gp_kernel = 1L, gp_nu = 0
  )
  expect_equal(devs, expected)
})

test_that("get_all_states sums components and centres differenced ones", {
  # state 1: a stationary and a differenced Gaussian process; state 2: no
  # components; state 3: a random walk stepping at time 3 of its 3-day free
  # window, held over the 2 time points after it
  stationary <- c(0.1, -0.2, 0.3, 0.0)
  differenced <- c(0, 0.2, 0.5, 0.4)
  states <- get_all_states(
    state_level = c(2, 3, 1.5), rw_levels = c(0, 0.3),
    gp_devs = c(stationary, differenced), comp_type = c(1L, 1L, 0L),
    comp_diff = c(0L, 1L, 1L), rw_run_level = c(1L, 2L),
    rw_centre_level = c(1L, 1L, 2L), gp_n_free = c(4L, 4L),
    state_total = c(4L, 2L, 5L), state_n_centre = c(3L, 2L, 3L),
    state_comp_n = c(2L, 0L, 1L), state_link = c(0L, 0L, 0L),
    state_seg_n = c(4L, 1L, 2L),
    state_seg = c(1:4, 1L, 1L, 1L, 1L, 2L, 2L, 2L)
  )
  rw <- c(0, 0, 0.3)
  expect_equal(
    states,
    c(
      2 * exp(stationary + differenced - mean(differenced[1:3])),
      rep(3, 2),
      1.5 * exp(c(rw, rw[3], rw[3]) - mean(rw))
    )
  )
})

test_that("get_all_states adds random walks that step at different times", {
  # walk A steps by 0.2 at time 2 and walk B by -0.1 at time 3: three runs
  a <- c(0, 0.2, 0.2, 0.2)
  b <- c(0, 0, -0.1, -0.1)
  states <- get_all_states(
    state_level = 2, rw_levels = c(0, 0.2, 0, -0.1), gp_devs = numeric(0),
    comp_type = c(0L, 0L), comp_diff = c(1L, 1L),
    rw_run_level = c(1L, 2L, 2L, 3L, 3L, 4L),
    rw_centre_level = c(1L, 2L, 2L, 3L, 3L, 4L), gp_n_free = integer(0),
    state_total = 4L, state_n_centre = 3L, state_comp_n = 2L,
    state_link = 0L, state_seg_n = 3L, state_seg = c(1L, 2L, 3L, 3L)
  )
  expect_equal(states, 2 * exp(a + b - mean(a[1:3]) - mean(b[1:3])))
})

test_that("state_slice reads a parameter's trajectory or a constant", {
  states <- c(1.2, 1.3, 1.4, 0.8, 0.9)
  offsets <- ragged_offsets(c(3L, 2L))
  expect_equal(state_slice(4L, 2L, 9, states, c(1L, 4L), offsets), c(0.8, 0.9))
  expect_equal(state_slice(2L, 3L, 9, states, c(1L, 4L), offsets), rep(9, 3))
  expect_equal(state_initial_values(states, offsets), c(1.2, 0.8))
})

test_that("gp_coefficients doubles the periodic kernel's coefficients", {
  expect_identical(gp_coefficients(c(1L, 2L), c(3L, 4L)), c(6L, 4L))
})

test_that("ragged_offsets gives the elements before each segment", {
  expect_identical(ragged_offsets(c(2L, 0L, 3L)), c(0L, 2L, 2L))
  expect_identical(ragged_offsets(integer(0)), integer(0))
})

test_that("build_gp_bases zero-pads each basis to the largest component", {
  phi <- build_gp_bases(
    max_points = 10L, max_coef = 4L, gp_n_free = c(8L, 10L),
    gp_diff = c(1L, 0L), gp_n_coef = c(4L, 2L), gp_M = c(4L, 2L),
    gp_boundary_scale = c(1.5, 2), gp_kernel = c(2L, 0L), gp_w0 = c(1, 1)
  )
  expect_length(phi, 2)
  expect_equal(phi[[1]][1:7, ], setup_gp(4L, 1.5, 7L, 0L, 1))
  expect_true(all(phi[[1]][8:10, ] == 0))
  expect_equal(phi[[2]][, 1:2], setup_gp(2L, 2, 10L, 0L, 1))
  expect_true(all(phi[[2]][, 3:4] == 0))
})

test_that("state_level_upper unbounds levels with an initial-value prior", {
  expect_identical(
    state_level_upper(
      params_upper = c(5, 10, 3), state_prior_on = c(1L, 0L),
      state_param_id = c(2L, 4L), params_variable_lookup = c(0L, 1L, 0L, 3L)
    ),
    c(Inf, 10, 3)
  )
})
