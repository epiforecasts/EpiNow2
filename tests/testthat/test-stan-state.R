skip_on_cran()
skip_on_os("windows")

test_that("rw_levels stacks each walk's levels from zero", {
  levels <- rw_levels(c(0.5, -0.2, 0.1), c(2L, 1L))
  expect_equal(levels, c(0, 0.5, 0.3, 0, 0.1))
  expect_equal(rw_levels(numeric(0), 0L), 0)
})

test_that("gp_n_points has one fewer point for a differenced GP", {
  expect_equal(gp_n_points(10, 0), 10)
  expect_equal(gp_n_points(10, 1), 9)
})

test_that("seg_values reads consecutive positions as a slice", {
  values <- c(10, 20, 30, 40)
  # two components' positions, stacked: 2 to 4, then 1, 1, 2
  pos <- c(2:4, 1L, 1L, 2L)
  expect_equal(seg_values(values, pos, 0L, 3L), c(20, 30, 40))
  # a random walk level repeated over several segments is gathered
  expect_equal(seg_values(values, pos, 3L, 3L), c(10, 10, 20))
})

test_that("spread_segs holds the last segment or gathers each time point", {
  # segments of two states, stacked: one per time point then held, and pairs
  seg <- c(1:3, 3L, 3L, 1L, 1L, 2L, 2L)
  expect_equal(spread_segs(c(1, 2, 3), seg, 0L, 5L), c(1, 2, 3, 3, 3))
  expect_equal(spread_segs(c(1, 2), seg, 5L, 4L), c(1, 1, 2, 2))
})

test_that("gp_dev_basis is the basis itself for a GP on the level", {
  expect_equal(
    gp_dev_basis(8L, 0L, 3L, 1.5, 0L, 1), setup_gp(3L, 1.5, 8L, 0L, 1)
  )
})

test_that("gp_dev_basis cumulates a differenced GP's increments from zero", {
  w <- c(0.5, -1, 0.3)
  increments <- setup_gp(3L, 1.5, 7L, 0L, 1) %*% w
  dev <- gp_dev_basis(8L, 1L, 3L, 1.5, 0L, 1) %*% w
  expect_equal(as.vector(dev), c(0, cumsum(increments)))
})

test_that("build_gp_basis places each GP's basis on the diagonal", {
  basis <- build_gp_basis(
    gp_n_free = c(8L, 10L), gp_diff = c(1L, 0L), gp_n_coef = c(4L, 2L),
    gp_M = c(4L, 2L), gp_boundary_scale = c(1.5, 2), gp_kernel = c(2L, 0L),
    gp_w0 = c(1, 1)
  )
  expect_identical(dim(basis), c(18L, 6L))
  expect_equal(basis[1:8, 1:4], gp_dev_basis(8L, 1L, 4L, 1.5, 0L, 1))
  expect_equal(basis[9:18, 5:6], gp_dev_basis(10L, 0L, 2L, 2, 0L, 1))
  expect_true(all(basis[1:8, 5:6] == 0))
  expect_true(all(basis[9:18, 1:4] == 0))
})

test_that("gp_devs gives each GP's deviation from its own basis", {
  # a differenced and a stationary GP with different windows and basis sizes
  nf <- c(10L, 8L)
  diff <- c(1L, 0L)
  m <- c(4L, 2L)
  L <- c(1.5, 2)
  alpha <- c(0.3, 0.2)
  rho <- c(2, 5)
  eta <- c(0.5, -1, 0.3, 0.8, -0.4, 1.2)
  ng <- nf - diff
  basis <- build_gp_basis(
    gp_n_free = nf, gp_diff = diff, gp_n_coef = m, gp_M = m,
    gp_boundary_scale = L, gp_kernel = c(2L, 2L), gp_w0 = c(1, 1)
  )
  expected <- unlist(lapply(1:2, function(p) {
    spd <- diagSPD_Matern32(
      alpha[p], rescale_gp_lengthscale(rho[p], ng[p]), L[p], m[p]
    )
    w <- spd * eta[c(0, cumsum(m))[p] + seq_len(m[p])]
    # the fundamental-frequency coefficient is used directly
    w[1] <- eta[c(0, cumsum(m))[p] + 1]
    noise <- setup_gp(m[p], L[p], ng[p], 0, 1) %*% w
    if (diff[p] == 1) c(0, cumsum(noise)) else as.vector(noise)
  }))
  devs <- gp_devs(
    eta, alpha, rho, basis, gp_n_free = nf, gp_diff = diff, gp_n_coef = m,
    gp_M = m, gp_boundary_scale = L, gp_kernel = c(2L, 2L),
    gp_nu = c(1.5, 1.5)
  )
  expect_equal(devs, expected)
})

test_that("gp_devs halves M for the periodic kernel's doubled coefficients", {
  nf <- 10L
  m_base <- 3L
  eta <- rnorm(2 * m_base)
  basis <- build_gp_basis(
    gp_n_free = nf, gp_diff = 0L, gp_n_coef = 2L * m_base, gp_M = m_base,
    gp_boundary_scale = 1.5, gp_kernel = 1L, gp_w0 = 1
  )
  x <- seq_len(nf)
  x <- 2 * (x - mean(x)) / (max(x) - 1)
  spd <- diagSPD_Periodic(0.5, rescale_gp_lengthscale(2, nf), m_base)
  weights <- spd * eta
  weights[c(1, m_base + 1)] <- eta[c(1, m_base + 1)]
  expected <- PHI_periodic(nf, m_base, 1, x) %*% weights
  devs <- gp_devs(
    eta, 0.5, 2, basis, gp_n_free = nf, gp_diff = 0L,
    gp_n_coef = 2L * m_base, gp_M = m_base, gp_boundary_scale = 1.5,
    gp_kernel = 1L, gp_nu = 0
  )
  expect_equal(devs, as.vector(expected))
})

test_that("gp_devs uses the fundamental-frequency coefficients directly", {
  nf <- c(10L, 9L)
  m <- c(3L, 2L)
  n_coef <- c(3L, 4L)
  L <- c(1.5, 2)
  alpha <- c(0.3, 0.2)
  rho <- c(2, 5)
  kernel <- c(2L, 1L)
  eta <- c(0.5, -1, 0.3, 0.8, -0.4, 1.2, 0.7)
  basis <- build_gp_basis(
    gp_n_free = nf, gp_diff = c(0L, 0L), gp_n_coef = n_coef, gp_M = m,
    gp_boundary_scale = L, gp_kernel = kernel, gp_w0 = c(1, 1)
  )
  spd1 <- diagSPD_Matern32(alpha[1], rescale_gp_lengthscale(rho[1], nf[1]), L[1], m[1])
  spd2 <- diagSPD_Periodic(alpha[2], rescale_gp_lengthscale(rho[2], nf[2]), m[2])
  w1 <- spd1 * eta[1:3]
  w1[1] <- eta[1]
  w2 <- spd2 * eta[4:7]
  w2[c(1, m[2] + 1)] <- eta[c(4, 4 + m[2])]
  expect_equal(
    gp_weights(
      eta, alpha, rho, gp_n_free = nf, gp_diff = c(0L, 0L), gp_n_coef = n_coef,
      gp_M = m, gp_boundary_scale = L, gp_kernel = kernel, gp_nu = c(1.5, 0)
    ),
    c(w1, w2)
  )
})

test_that("gp_prior_sd is the spectral density at the centred coefficients", {
  nf <- c(10L, 9L)
  alpha <- c(0.3, 0.2)
  rho <- c(2, 5)
  L <- c(1.5, 2)
  sds <- gp_prior_sd(
    alpha, rho, gp_n_free = nf, gp_diff = c(0L, 0L), gp_n_coef = c(3L, 4L),
    gp_M = c(3L, 2L), gp_boundary_scale = L, gp_kernel = c(2L, 1L),
    gp_nu = c(1.5, 0)
  )
  matern <- diagSPD_Matern32(alpha[1], rescale_gp_lengthscale(rho[1], nf[1]), L[1], 3)
  periodic <- diagSPD_Periodic(alpha[2], rescale_gp_lengthscale(rho[2], nf[2]), 2)
  expect_equal(sds, c(matern[1], 1, 1, periodic[1], 1, periodic[3], 1))
})

test_that("centring_weights spread the centring window over the segments", {
  # a random walk with segments of 2, 2 and 3 time points centred over 5 of
  # them, and a Gaussian process with a segment per free time point centred
  # over 3
  weights <- centring_weights(
    state_length = c(7L, 6L), state_n_centre = c(5L, 3L),
    state_seg_n = c(3L, 4L),
    state_seg = c(1L, 1L, 2L, 2L, 3L, 3L, 3L, 1:4, 4L, 4L)
  )
  expect_equal(weights, c(2 / 5, 2 / 5, 1 / 5, 1 / 3, 1 / 3, 1 / 3, 0))
})

test_that("get_all_states sums components and centres differenced ones", {
  # state 1: a stationary and a differenced Gaussian process; state 2: a random
  # walk stepping at time 3 of its 3-day free window, held over the 2 time
  # points after it
  stationary <- c(0.1, -0.2, 0.3, 0.0)
  differenced <- c(0, 0.2, 0.5, 0.4)
  states <- get_all_states(
    state_level = c(2, 1.5),
    comp_values = c(0, 0.3, stationary, differenced),
    comp_seg_value = c(3:6, 7:10, 1L, 2L), comp_diff = c(0L, 1L, 1L),
    seg_weight = centring_weights(
      c(4L, 5L), c(3L, 3L), c(4L, 2L), c(1:4, 1L, 1L, 2L, 2L, 2L)
    ),
    state_length = c(4L, 5L), state_comp_n = c(2L, 1L),
    state_seg_n = c(4L, 2L), state_seg = c(1:4, 1L, 1L, 2L, 2L, 2L),
    state_link = c(0L, 0L)
  )
  rw <- c(0, 0, 0.3)
  expect_equal(
    states,
    c(
      2 * exp(stationary + differenced - mean(differenced[1:3])),
      1.5 * exp(c(rw, rw[3], rw[3]) - mean(rw))
    )
  )
})

test_that("get_all_states adds random walks that step at different times", {
  # walk A steps by 0.2 at time 2 and walk B by -0.1 at time 3: three segments
  a <- c(0, 0.2, 0.2, 0.2)
  b <- c(0, 0, -0.1, -0.1)
  states <- get_all_states(
    state_level = 2, comp_values = c(0, 0.2, 0, -0.1),
    comp_seg_value = c(1L, 2L, 2L, 3L, 3L, 4L), comp_diff = c(1L, 1L),
    seg_weight = centring_weights(4L, 3L, 3L, c(1L, 2L, 3L, 3L)),
    state_length = 4L, state_comp_n = 2L, state_seg_n = 3L,
    state_seg = c(1L, 2L, 3L, 3L), state_link = 0L
  )
  expect_equal(states, 2 * exp(a + b - mean(a[1:3]) - mean(b[1:3])))
})

test_that("get_all_states holds a Gaussian process state beyond its window", {
  dev <- c(0, 0.1, 0.3)
  states <- get_all_states(
    state_level = 1.5, comp_values = dev, comp_seg_value = 1:3,
    comp_diff = 0L, seg_weight = centring_weights(5L, 3L, 3L, c(1:3, 3L, 3L)),
    state_length = 5L, state_comp_n = 1L, state_seg_n = 3L,
    state_seg = c(1:3, 3L, 3L), state_link = 0L
  )
  expect_equal(states, 1.5 * exp(dev[c(1:3, 3, 3)]))
})

test_that("get_all_states adds the level on the identity scale", {
  dev <- c(0, 0.2, -0.5)
  states <- get_all_states(
    state_level = 0.3, comp_values = dev, comp_seg_value = 1:3,
    comp_diff = 1L, seg_weight = centring_weights(3L, 2L, 3L, 1:3),
    state_length = 3L, state_comp_n = 1L, state_seg_n = 3L, state_seg = 1:3,
    state_link = 1L
  )
  expect_equal(states, 0.3 - mean(dev[1:2]) + dev)
})

test_that("get_all_states gives a zero-level identity state its component", {
  # a random walk state followed by a Gaussian process around zero on the
  # identity scale, as in back-calculation, which equals its deviations
  dev <- c(0.1, -0.2, 0.4)
  states <- get_all_states(
    state_level = c(2, 0), comp_values = c(0, 0.3, dev),
    comp_seg_value = c(1L, 2L, 3:5), comp_diff = c(1L, 0L),
    seg_weight = centring_weights(
      c(3L, 3L), c(2L, 3L), c(2L, 3L), c(1L, 2L, 2L, 1:3)
    ),
    state_length = c(3L, 3L), state_comp_n = c(1L, 1L),
    state_seg_n = c(2L, 3L), state_seg = c(1L, 2L, 2L, 1:3),
    state_link = c(0L, 1L)
  )
  rw <- c(0, 0.3, 0.3)
  expect_equal(states, c(2 * exp(rw - mean(rw[1:2])), dev))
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

test_that("state_level_upper unbounds levels with an initial-value prior", {
  expect_identical(
    state_level_upper(
      params_upper = c(5, 10, 3), state_prior_on = c(1L, 0L),
      state_param_id = c(2L, 4L), params_variable_lookup = c(0L, 1L, 0L, 3L)
    ),
    c(Inf, 10, 3)
  )
})
