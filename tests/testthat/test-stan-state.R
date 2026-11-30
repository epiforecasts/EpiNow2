skip_on_cran()
skip_on_os("windows")

test_that("rw_dev steps on the knot days", {
  steps <- c(0.5, -0.2)
  dev <- rw_dev(n_free = 8, steps = steps, knots = c(3L, 6L))
  expect_equal(dev, c(0, 0, 0.5, 0.5, 0.5, 0.3, 0.3, 0.3))
  expect_equal(rw_dev(4, numeric(0), integer(0)), rep(0, 4))
})

test_that("rw_dev matches a legacy rw = 7 breakpoint vector", {
  steps <- c(0.5, -0.2)
  n <- 20
  dev <- rw_dev(n_free = n, steps = steps, knots = as.integer(seq(7, n, 7)))
  # previous implementation: level index floor(i / rw)
  levels <- c(0, cumsum(steps))[floor(seq_len(n) / 7) + 1]
  expect_equal(dev, levels)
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
    t = 15, n_free = 10, level = 1, dev = dev, shift = 0, link = 0
  )
  expect_length(traj, 15)
  expect_equal(traj[1:10], exp(dev))
  expect_equal(traj[11:15], rep(traj[10], 5))
})

test_that("assemble_state subtracts the centring shift from the level", {
  dev <- c(0, 0.2, 0.5, 0.1)
  traj <- assemble_state(
    t = 4, n_free = 4, level = 2, dev = dev, shift = centring_shift(dev, 3),
    link = 0
  )
  expect_equal(log(traj), log(2) + dev - mean(dev[1:3]))
})

test_that("rw_devs stacks the deviation of each random walk", {
  steps <- c(0.5, -0.2, 0.1)
  devs <- rw_devs(
    steps, rw_n_free = c(5L, 4L), rw_n_steps = c(2L, 1L),
    rw_knots_offset = c(0L, 2L), rw_knots = c(2L, 4L, 3L)
  )
  expect_equal(
    devs,
    c(rw_dev(5, steps[1:2], c(2L, 4L)), rw_dev(4, steps[3], 3L))
  )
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
  # state 1: a stationary and a differenced component; state 2: no
  # components; state 3: a random walk held after its free window
  comp_devs <- c(
    0.1, -0.2, 0.3, 0.0, # stationary, state 1
    0, 0.2, 0.5, 0.4, # differenced, state 1
    0, 0, 0.3 # random walk, state 3
  )
  states <- get_all_states(
    state_level = c(2, 3, 1.5), comp_devs = comp_devs,
    comp_dev_offset = c(0L, 4L, 8L), comp_diff = c(0L, 1L, 1L),
    state_total = c(4L, 2L, 5L), state_n_free = c(4L, 2L, 3L),
    state_n_centre = c(3L, 2L, 3L), state_comp_offset = c(0L, 2L, 2L),
    state_comp_n = c(2L, 0L, 1L), state_link = c(0L, 0L, 0L)
  )
  differenced <- comp_devs[5:8]
  rw <- comp_devs[9:11]
  expect_equal(
    states,
    c(
      2 * exp(comp_devs[1:4] + differenced - mean(differenced[1:3])),
      rep(3, 2),
      1.5 * exp(c(rw, rw[3], rw[3]) - mean(rw))
    )
  )
})

test_that("state_slice reads a parameter's trajectory or a constant", {
  states <- c(1.2, 1.3, 1.4, 0.8, 0.9)
  offsets <- ragged_offsets(c(3L, 2L))
  expect_equal(state_slice(4L, 2L, 9, states, c(1L, 4L), offsets), c(0.8, 0.9))
  expect_equal(state_slice(2L, 3L, 9, states, c(1L, 4L), offsets), rep(9, 3))
  expect_equal(state_initial_values(states, offsets), c(1.2, 0.8))
})

test_that("component_dev_offsets puts random walks before GPs", {
  expect_identical(
    component_dev_offsets(
      comp_type = c(1L, 0L, 0L, 1L), comp_pos = c(1L, 1L, 2L, 2L),
      rw_n_free = c(5L, 3L), gp_n_free = c(4L, 6L)
    ),
    c(8L, 0L, 5L, 12L)
  )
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
