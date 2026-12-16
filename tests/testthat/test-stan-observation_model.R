skip_on_cran()
skip_on_os("windows")

test_that("reporting_phi returns overdispersion or Poisson fallback", {
  reporting_overdispersion <- 0.5
  # Negative binomial: phi is the inverse square of the overdispersion
  expect_equal(
    reporting_phi(reporting_overdispersion, 1),
    1 / reporting_overdispersion^2
  )
  # Poisson: large phi so the negative binomial behaves like a Poisson
  expect_equal(reporting_phi(reporting_overdispersion, 0), 1e5)
})

test_that("day_of_week_effect applies day of week effect correctly", {
  reports <- c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  day_of_week <- c(1, 2, 3, 1, 2, 3, 1, 2, 3, 1)
  effect <- c(1.0, 1.1, 1.2)

  expected <- reports * effect[day_of_week] * 3
  result <- day_of_week_effect(reports, day_of_week, effect)

  expect_equal(result, expected)
})

test_that("scale_obs scales reports by fraction observed", {
  reports <- c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  frac_obs <- 0.5

  expected <- c(50, 100, 150, 200, 250, 300, 350, 400, 450, 500)
  result <- scale_obs(reports, frac_obs)

  expect_equal(result, expected)
})

test_that("truncate_obs truncates reports correctly", {
  reports <- c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  trunc_rev_cmf <- c(1.0, 0.9, 0.8, 0.7, 0.6, 0.5, 0.4, 0.3, 0.2, 0.1)

  expected_truncate <- c(100, 180, 240, 280, 300, 300, 280, 240, 180, 100)
  result_truncate <- truncate_obs(reports, trunc_rev_cmf, reconstruct = 0)

  expect_equal(result_truncate, expected_truncate)

  result_reconstruct <- truncate_obs(expected_truncate, trunc_rev_cmf, reconstruct = 1)

  expect_equal(result_reconstruct, reports)
})

test_that("accumulate_reports rolls unobserved reports into the next time point", {
  reports <- c(10, 12, 8, 15, 20)
  accumulate <- c(0, 1, 0, 0)

  expected <- c(10, 12, 20, 15, 20)
  result <- accumulate_reports(reports, accumulate)

  expect_equal(result, expected)
})

test_that("accumulate_reports returns reports unchanged when nothing accumulates", {
  reports <- c(10, 12, 8, 15, 20)
  accumulate <- c(0, 0, 0, 0)

  result <- accumulate_reports(reports, accumulate)

  expect_equal(result, reports)
})

test_that("scale_obs_vec scales each report by its own fraction observed", {
  reports <- c(100, 200, 300)
  frac_obs <- c(0.4, 0.5, 0.1)
  expect_equal(scale_obs_vec(reports, frac_obs), c(40, 100, 30))
  expect_equal(
    scale_obs_vec(reports, rep(0.5, 3)), scale_obs(reports, 0.5)
  )
})
