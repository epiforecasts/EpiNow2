skip_on_cran()

# Integration tests (MCMC-based) ------------------------------------------
# These tests run actual MCMC sampling and are slow.

# Helper to simulate delays and build a date-based linelist
generate_linelist <- function(
    n = 500, rdist = rlnorm, D = 30,
    pwindow = 1, swindow = 1,
    rprimary = stats::runif, rprimary_args = list(),
    weight = 1,
    ...) {
  delays <- primarycensored::rprimarycensored(
    n = n, rdist = rdist,
    pwindow = pwindow, swindow = swindow, D = D,
    rprimary = rprimary, rprimary_args = rprimary_args,
    ...
  )
  origin <- as.Date("2023-01-01")
  pdate_lwr <- origin + sample(0:20, n, replace = TRUE)
  data.frame(
    pdate_lwr = pdate_lwr,
    sdate_lwr = pdate_lwr + delays,
    obs_date = pdate_lwr + D,
    n = weight
  )
}

test_that("correctly recovers normal parameters with date input", {
  skip_if_not_installed("primarycensored")

  set.seed(321)
  true_mean <- 10
  true_sd <- 2

  linelist <- generate_linelist(
    n = 1000, rdist = stats::rnorm,
    mean = true_mean, sd = true_sd
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    prior = Normal(mean = Normal(5, 5), sd = Normal(1, 1)),
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  params <- get_parameters(result)$delay
  expect_equal(params$distribution, "normal")

  est_mean <- params$parameters$mean$parameters$mean
  est_sd <- params$parameters$sd$parameters$mean

  expect_true(abs(est_mean - true_mean) < 0.5)
  expect_true(abs(est_sd - true_sd) < 0.5)
})

test_that("correctly recovers exponential parameters with date input", {
  skip_if_not_installed("primarycensored")

  set.seed(654)
  true_rate <- 0.2

  linelist <- generate_linelist(
    n = 1000, rdist = stats::rexp,
    rate = true_rate
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    prior = Exponential(rate = Normal(0.5, 0.5)),
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  params <- get_parameters(result)$delay
  expect_equal(params$distribution, "exp")

  est_rate <- params$parameters$rate$parameters$mean

  expect_true(abs(est_rate - true_rate) < 0.05)
})

test_that("correctly recovers weibull parameters with date input", {
  skip_if_not_installed("primarycensored")

  set.seed(987)
  true_shape <- 2
  true_scale <- 10

  linelist <- generate_linelist(
    n = 1000, rdist = stats::rweibull,
    shape = true_shape, scale = true_scale
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    prior = Weibull(shape = Normal(2, 2), scale = Normal(5, 5)),
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  params <- get_parameters(result)$delay
  expect_equal(params$distribution, "weibull")

  est_shape <- params$parameters$shape$parameters$mean
  est_scale <- params$parameters$scale$parameters$mean

  expect_true(abs(est_shape - true_shape) < 0.5)
  expect_true(abs(est_scale - true_scale) < 1.0)
})

test_that("correctly weights observations with the n column", {
  skip_if_not_installed("primarycensored")

  set.seed(246)
  true_meanlog <- log(5)
  true_sdlog <- 0.5

  # Simulate 100 unique observations, each with weight 10 (1000 total)
  linelist <- generate_linelist(
    n = 100, rdist = rlnorm,
    meanlog = true_meanlog, sdlog = true_sdlog,
    weight = 10
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  params <- get_parameters(result)$delay
  est_meanlog <- params$parameters$meanlog$parameters$mean
  est_sdlog <- params$parameters$sdlog$parameters$mean

  expect_true(abs(est_meanlog - true_meanlog) < 0.3)
  expect_true(abs(est_sdlog - true_sdlog) < 0.2)
})

test_that("correctly handles obs_time_threshold", {
  skip_if_not_installed("primarycensored")

  set.seed(135)
  true_meanlog <- log(5)
  true_sdlog <- 0.5

  # Simulate data where some observations are very far from truncation
  # D is 60, but max delay is much smaller
  linelist <- generate_linelist(
    n = 200, rdist = rlnorm, D = 60,
    meanlog = true_meanlog, sdlog = true_sdlog
  )

  # With obs_time_threshold = 1.1, many should be set to Inf
  # Max delay is around 15-20, so threshold is ~22. D=60 is > 22.
  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    obs_time_threshold = 1.1,
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  expect_s3_class(result, "estimate_dist")
  # Verify that some observations in the Stan data have D = Inf
  # (which is passed as a very large number or handled in the model)
  # Actually in R code we set it to Inf.
  expect_true(any(is.infinite(result$args$D)))

  params <- get_parameters(result)$delay
  expect_true(abs(params$parameters$meanlog$parameters$mean - true_meanlog) < 0.3)
})

test_that("correctly recovers lognormal parameters with date input", {
  skip_if_not_installed("primarycensored")

  set.seed(123)
  true_meanlog <- log(5)
  true_sdlog <- 0.5

  linelist <- generate_linelist(
    n = 500, rdist = rlnorm,
    meanlog = true_meanlog, sdlog = true_sdlog
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  expect_s3_class(result, "estimate_dist")
  expect_s3_class(result, "epinowfit")
  expect_true(!is.null(result$fit))
  expect_true(!is.null(result$args))
  expect_true(!is.null(result$data))

  params <- get_parameters(result)
  expect_true("delay" %in% names(params))
  dist_spec <- params$delay
  expect_s3_class(dist_spec, "dist_spec")
  expect_equal(dist_spec$distribution, "lognormal")

  est_meanlog <- dist_spec$parameters$meanlog$parameters$mean
  est_sdlog <- dist_spec$parameters$sdlog$parameters$mean

  expect_true(abs(est_meanlog - true_meanlog) < 0.3)
  expect_true(abs(est_sdlog - true_sdlog) < 0.2)

  summarised <- summary(result, CrIs = 0.5)
  expect_s3_class(summarised, "summary.estimate_dist")
  expect_equal(summarised$variable, c("meanlog", "sdlog"))
  expect_equal(summarised$mean, c(est_meanlog, est_sdlog), tolerance = 1e-3)
  expect_true(all(c("lower_50", "upper_50") %in% colnames(summarised)))
  expect_equal(attr(summarised, "distribution"), "lognormal")
  expect_equal(attr(summarised, "n_obs"), nrow(linelist))
  expect_equal(attr(summarised, "n_untruncated"), 0)
  expect_output(print(summarised), "Delay distribution: lognormal")

  raw <- get_samples(result, format = "list")
  samples <- get_samples(result)
  expect_equal(nrow(samples), 2 * nrow(raw$delay_params))
  expect_equal(
    samples[variable == "meanlog", value], raw$delay_params[, 1]
  )
  expect_equal(samples[variable == "sdlog", value], raw$delay_params[, 2])
  expect_equal(mean(samples[variable == "sdlog", value]), est_sdlog)
})

test_that("correctly recovers gamma parameters with date input", {
  skip_if_not_installed("primarycensored")

  set.seed(456)
  true_shape <- 5
  true_rate <- 1

  linelist <- generate_linelist(
    n = 500, rdist = rgamma,
    shape = true_shape, rate = true_rate
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    prior = Gamma(shape = Normal(2, 2), rate = Normal(0.5, 0.5)),
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  expect_s3_class(result, "estimate_dist")
  expect_s3_class(result, "epinowfit")

  params <- get_parameters(result)
  dist_spec <- params$delay
  expect_s3_class(dist_spec, "dist_spec")
  expect_equal(dist_spec$distribution, "gamma")

  est_shape <- dist_spec$parameters$shape$parameters$mean
  est_rate <- dist_spec$parameters$rate$parameters$mean

  expect_true(abs(est_shape - true_shape) < 0.75)
  expect_true(abs(est_rate - true_rate) < 0.3)
})

test_that("correctly recovers gamma parameters with expgrowth primary", {
  skip_if_not_installed("primarycensored")

  set.seed(202)
  true_shape <- 5
  true_rate <- 1
  true_r <- -0.1

  linelist <- generate_linelist(
    n = 1000, rdist = stats::rgamma,
    shape = true_shape, rate = true_rate,
    rprimary = primarycensored::rexpgrowth,
    rprimary_args = list(r = true_r)
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    prior = Gamma(shape = Normal(2, 2), rate = Normal(0.5, 0.5)),
    primary = "expgrowth",
    primary_params = true_r,
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  params <- get_parameters(result)$delay
  expect_equal(params$distribution, "gamma")

  est_shape <- params$parameters$shape$parameters$mean
  est_rate <- params$parameters$rate$parameters$mean

  expect_true(abs(est_shape - true_shape) < 1.0)
  expect_true(abs(est_rate - true_rate) < 0.5)
})

test_that("correctly handles varying censoring windows", {
  skip_if_not_installed("primarycensored")

  set.seed(789)
  n <- 500
  true_meanlog <- 1.5
  true_sdlog <- 0.75

  pwindows <- sample.int(2, n, replace = TRUE)
  swindows <- sample.int(2, n, replace = TRUE)
  obs_times <- sample(20:30, n, replace = TRUE)

  delays <- mapply(
    function(pw, sw, D) {
      primarycensored::rprimarycensored(
        1, rlnorm,
        meanlog = true_meanlog, sdlog = true_sdlog,
        pwindow = pw, swindow = sw, D = D
      )
    },
    pwindows, swindows, obs_times
  )

  # Filter observations not yet fully observed
  keep <- obs_times >= delays + swindows
  delays <- delays[keep]
  pwindows <- pwindows[keep]
  swindows <- swindows[keep]
  obs_times <- obs_times[keep]

  pdate_lwr <- as.Date("2023-01-01") +
    sample(0:13, sum(keep), replace = TRUE)

  linelist <- data.frame(
    pdate_lwr = pdate_lwr,
    pdate_upr = pdate_lwr + pwindows,
    sdate_lwr = pdate_lwr + delays,
    sdate_upr = pdate_lwr + delays + swindows,
    obs_date = pdate_lwr + obs_times
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  expect_s3_class(result, "estimate_dist")
  params <- get_parameters(result)
  dist_spec <- params$delay
  expect_equal(dist_spec$distribution, "lognormal")

  est_meanlog <- dist_spec$parameters$meanlog$parameters$mean
  est_sdlog <- dist_spec$parameters$sdlog$parameters$mean

  expect_true(abs(est_meanlog - true_meanlog) < 0.3)
  expect_true(abs(est_sdlog - true_sdlog) < 0.2)
})

test_that("errors for numeric vector input", {
  delays <- as.integer(rlnorm(50, log(3), 0.3))

  expect_error(
    estimate_dist(delays),
    "data.frame"
  )
})

test_that("correctly recovers parameters with expgrowth primary", {
  skip_if_not_installed("primarycensored")

  set.seed(101)
  true_meanlog <- log(5)
  true_sdlog <- 0.5
  true_r <- 0.2

  linelist <- generate_linelist(
    n = 500, rdist = rlnorm,
    meanlog = true_meanlog, sdlog = true_sdlog,
    rprimary = primarycensored::rexpgrowth,
    rprimary_args = list(r = true_r)
  )

  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    primary = "expgrowth",
    primary_params = true_r,
    stan = stan_opts(samples = 1000, chains = 2, seed = 12345),
    verbose = FALSE
  )))

  expect_s3_class(result, "estimate_dist")

  params <- get_parameters(result)
  dist_spec <- params$delay
  expect_equal(dist_spec$distribution, "lognormal")

  est_meanlog <- dist_spec$parameters$meanlog$parameters$mean
  est_sdlog <- dist_spec$parameters$sdlog$parameters$mean

  expect_true(abs(est_meanlog - true_meanlog) < 0.3)
  expect_true(abs(est_sdlog - true_sdlog) < 0.2)
})

# Input validation tests ---------------------------------------------------

test_that("errors for a distribution unknown to primarycensored", {
  expect_error(
    EpiNow2:::.get_dist_id("foo"),
    "Unsupported distribution: foo"
  )
})

test_that("prepare_linelist_data assumes daily censoring by default", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + c(0, 0, 1),
    sdate_lwr = origin + c(2, 2, 4)
  )
  # obs_date defaults to max(sdate_upr)
  expected <- data.frame(
    delay_lwr = c(3L, 2L),
    delay_upr = c(4L, 3L),
    pwindow = c(1L, 1L),
    relative_obs_time = c(4, 5),
    n = c(1L, 2L)
  )
  expect_equal(EpiNow2:::.prepare_linelist_data(linelist), expected)
})

test_that("prepare_linelist_data uses supplied censoring windows", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + c(0, 0),
    pdate_upr = origin + c(7, 7),
    sdate_lwr = origin + c(3, 3),
    sdate_upr = origin + c(5, 5),
    obs_date = origin + 6,
    n = c(2, 3)
  )
  expected <- data.frame(
    delay_lwr = 3L, delay_upr = 5L, pwindow = 7L,
    relative_obs_time = 6, n = 5L
  )
  expect_equal(EpiNow2:::.prepare_linelist_data(linelist), expected)
})

test_that("prepare_linelist_data marks distant observations as untruncated", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + c(0, 10),
    sdate_lwr = origin + c(2, 12),
    obs_date = origin + 14
  )
  # observations more than 2 * max(delay_upr) = 6 days from obs_date are
  # treated as untruncated
  messages <- testthat::capture_messages(
    out <- EpiNow2:::.prepare_linelist_data(linelist, verbose = TRUE)
  )
  expect_match(messages, "Setting 1 observation", all = FALSE)
  expect_equal(sort(out$relative_obs_time), c(4, Inf))
  out <- EpiNow2:::.prepare_linelist_data(linelist, obs_time_threshold = 5)
  expect_equal(sort(out$relative_obs_time), c(4, 14))
})

test_that("prepare_linelist_data errors for bad censoring windows", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + 0:1,
    sdate_lwr = origin + 3:4,
    obs_date = origin + 10
  )
  expect_error(
    EpiNow2:::.prepare_linelist_data(
      cbind(linelist, pdate_upr = linelist$pdate_lwr)
    ),
    "pdate_upr must be > pdate_lwr"
  )
  expect_error(
    EpiNow2:::.prepare_linelist_data(
      cbind(linelist, sdate_upr = linelist$sdate_lwr - 1)
    ),
    "sdate_upr must be > sdate_lwr"
  )
  expect_error(
    EpiNow2:::.prepare_linelist_data(
      transform(linelist, obs_date = pdate_lwr)
    ),
    "obs_date must be > pdate_lwr"
  )
})

test_that("prepare_linelist_data errors for bad column types", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(pdate_lwr = origin + 0:1, sdate_lwr = 3:4)
  expect_error(EpiNow2:::.prepare_linelist_data(linelist), "sdate_lwr")
  linelist$sdate_lwr <- origin + 3:4
  expect_error(
    EpiNow2:::.prepare_linelist_data(cbind(linelist, n = c(1, 0))),
    "Assertion on 'n' failed: Element 2 is not >= 1",
    fixed = TRUE
  )
})

test_that("errors for missing required columns", {
  bad_df <- data.frame(
    x = as.Date("2023-01-01") + 1:10,
    y = as.Date("2023-01-11") + 1:10
  )

  expect_error(
    estimate_dist(bad_df),
    "must have columns"
  )
})

test_that("errors for negative delays", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + 5:9,
    sdate_lwr = origin + 0:4,
    obs_date = origin + 30
  )

  expect_error(
    estimate_dist(linelist),
    "negative delay"
  )
})

test_that("errors when obs_date is earlier than sdate_upr", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + 0:4,
    sdate_lwr = origin + 5:9,
    obs_date = origin + 3:7
  )

  expect_error(
    estimate_dist(linelist),
    "obs_date.*earlier than sdate_upr"
  )
})

test_that("errors for expgrowth without primary_params", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + 0:4,
    sdate_lwr = origin + 5:9
  )

  expect_error(
    estimate_dist(
      linelist,
        primary = "expgrowth"
    ),
    "primary_params must be a single numeric value"
  )
})

test_that("warns when all observed delays are identical", {
  skip_if_not_installed("primarycensored")

  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin,
    sdate_lwr = origin + 3L,
    obs_date = origin + 30
  )

  # Warning fires before Stan starts; tryCatch absorbs any
  # subsequent sampling failure so the assertion stays clean.
  expect_warning(
    tryCatch(
      suppressMessages(estimate_dist(
        linelist,
            stan = stan_opts(samples = 1, chains = 1, warmup = 1, seed = 1)
      )),
      error = function(e) NULL
    ),
    "Near-zero variance in observed delays" # matches cli_warn text
  )
})

test_that("correctly handles constant delays without non-finite init", {
  skip_if_not_installed("primarycensored")
  skip_integration()

  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + 0:9,
    sdate_lwr = origin + 0:9 + 3L,
    obs_date = origin + 30
  )

  expect_no_error(
    suppressWarnings(suppressMessages(estimate_dist(
      linelist,
        stan = stan_opts(samples = 100, chains = 1, warmup = 100, seed = 12345),
      verbose = FALSE
    )))
  )
})

test_that("errors for unsupported primary distribution", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + 0:4,
    sdate_lwr = origin + 5:9
  )

  expect_error(
    estimate_dist(linelist, primary = "weibull"),
    "Unsupported primary distribution"
  )
})

test_that("errors for a prior that is not an uncertain dist_spec", {
  linelist <- data.frame(
    pdate_lwr = as.Date("2023-01-01") + 0:4,
    sdate_lwr = as.Date("2023-01-01") + 5:9
  )

  expect_error(
    estimate_dist(linelist, prior = LogNormal(meanlog = 1, sdlog = 0.5)),
    "fixed parameters: meanlog, sdlog"
  )
  expect_error(
    estimate_dist(
      linelist,
      prior = LogNormal(meanlog = Normal(1, 1), sdlog = 0.5)
    ),
    "fixed parameters: sdlog"
  )
  expect_error(estimate_dist(linelist, prior = 1), "dist_spec")
  expect_error(
    estimate_dist(
      linelist,
      prior = c(
        LogNormal(meanlog = Normal(1, 1), sdlog = Normal(0.5, 0.5)),
        Gamma(shape = Normal(2, 2), rate = Normal(0.5, 0.5))
      )
    ),
    "single parametric"
  )
})

test_that("deprecated dist and priors still validate their input", {
  linelist <- data.frame(
    pdate_lwr = as.Date("2023-01-01") + 0:4,
    sdate_lwr = as.Date("2023-01-01") + 5:9
  )

  lifecycle::expect_deprecated(expect_error(
    estimate_dist(linelist, dist = "cauchy"),
    "Unsupported distribution"
  ))
  lifecycle::expect_deprecated(expect_error(
    estimate_dist(
      linelist,
      dist = "lognormal",
      priors = list(mu = Normal(1, 1), sigma = Normal(0.5, 0.5))
    ),
    "Invalid prior names"
  ))
})

test_that("a positional family string is treated as the deprecated dist", {
  linelist <- data.frame(
    pdate_lwr = as.Date("2023-01-01") + 0:4,
    sdate_lwr = as.Date("2023-01-01") + 5:9
  )
  # The string goes to `dist` and the list to `priors`, so the invalid priors
  # error follows the deprecation warning
  lifecycle::expect_deprecated(expect_error(
    estimate_dist(
      linelist, "lognormal",
      list(mu = Normal(1, 1), sigma = Normal(0.5, 0.5))
    ),
    "Invalid prior names"
  ))
  lifecycle::expect_deprecated(expect_error(
    estimate_dist(linelist, "cauchy"),
    "Unsupported distribution"
  ))
})

test_that("estimate_dist(linelist, \"gamma\") warns and does not error", {
  skip_if_not_installed("primarycensored")
  skip_integration()

  set.seed(11)
  linelist <- generate_linelist(
    n = 100, rdist = rgamma, shape = 5, rate = 1
  )
  expect_no_error(lifecycle::expect_deprecated(
    result <- suppressMessages(estimate_dist(
      linelist, "gamma",
      stan = stan_opts(samples = 100, chains = 1, warmup = 100, seed = 1)
    ))
  ))
  expect_equal(get_parameters(result)$distribution, "gamma")
})

test_that("prior cannot be combined with deprecated arguments", {
  linelist <- data.frame(
    pdate_lwr = as.Date("2023-01-01") + 0:4,
    sdate_lwr = as.Date("2023-01-01") + 5:9
  )
  gamma_prior <- Gamma(shape = Normal(2, 2), rate = Normal(0.5, 0.5))
  expect_error(
    estimate_dist(linelist, prior = gamma_prior, dist = "normal"),
    "cannot be combined"
  )
  lifecycle::expect_deprecated(expect_error(
    estimate_dist(
      linelist,
      prior = Gamma(shape = Normal(2, 2), rate = Normal(0.5, 0.5), max = 30),
      max_value = 20
    ),
    "cannot be combined"
  ))
})

test_that("the family, priors and maximum are read from the prior", {
  skip_if_not_installed("primarycensored")
  skip_integration()

  set.seed(11)
  linelist <- generate_linelist(
    n = 300, rdist = rgamma, shape = 5, rate = 1
  )
  prior <- suppressWarnings(Gamma(
    mean = Normal(5, 1), sd = Normal(2, 0.5), max = 25
  ))
  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    prior = prior,
    stan = stan_opts(samples = 200, chains = 1, warmup = 200, seed = 1)
  )))

  expect_equal(result$args$dist, "gamma")
  expect_equal(result$args$max_value, 25)
  expect_equal(
    as.numeric(result$args$prior_dist_params),
    as.numeric(unlist(lapply(prior$parameters, get_parameters)))
  )
  expect_equal(get_parameters(result)$delay$distribution, "gamma")
})

test_that("deprecated dist, priors and max_value still fit", {
  skip_if_not_installed("primarycensored")
  skip_integration()

  set.seed(12)
  linelist <- generate_linelist(
    n = 200, rdist = rlnorm, meanlog = log(5), sdlog = 0.5
  )
  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    dist = "lognormal",
    priors = list(meanlog = Normal(1, 1), sdlog = Normal(0.5, 0.5)),
    max_value = 20,
    stan = stan_opts(samples = 100, chains = 1, warmup = 100, seed = 1)
  )))
  expect_equal(result$args$max_value, 20)
  expect_equal(get_parameters(result)$delay$distribution, "lognormal")
})

test_that("negative delays error via prepare_linelist_data", {
  origin <- as.Date("2023-01-01")
  linelist <- data.frame(
    pdate_lwr = origin + c(5, 6, 0, 1, 2),
    sdate_lwr = origin + c(2, 3, 5, 6, 7),
    obs_date = origin + 30
  )

  expect_error(
    EpiNow2:::.prepare_linelist_data(linelist),
    "negative delay"
  )
})

# Deprecation tests --------------------------------------------------------

test_that("estimate_delay correctly shows deprecation warning", {
  set.seed(111)
  delays <- rlnorm(30, log(5), 0.5)

  expect_warning(
    suppressMessages(
      estimate_delay(delays, samples = 100, bootstraps = 1)
    ),
    "deprecated"
  )
})

test_that(".prior_max treats an unconstrained prior as having no maximum", {
  expect_null(.prior_max(LogNormal(
    meanlog = Normal(2, 0.5), sdlog = Normal(1, 0.3)
  )))
  expect_null(.prior_max(structure(list(), max = Inf)))
  expect_equal(.prior_max(structure(list(), max = 25)), 25)
})

test_that("the default prior gives the largest upper delay as the maximum", {
  skip_if_not_installed("primarycensored")
  skip_integration()

  set.seed(12)
  linelist <- generate_linelist(
    n = 300, rdist = rgamma, shape = 5, rate = 1
  )
  result <- suppressWarnings(suppressMessages(estimate_dist(
    linelist,
    stan = stan_opts(samples = 200, chains = 1, warmup = 200, seed = 1)
  )))
  expect_true(is.finite(result$args$max_value))
  expect_equal(result$args$max_value, max(result$args$delay_upper))
})
