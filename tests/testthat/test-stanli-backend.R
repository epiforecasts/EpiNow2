models <- c(
  "estimate_infections", "simulate_infections", "estimate_secondary",
  "simulate_secondary", "estimate_truncation", "estimate_dist", "dist_fit"
)
stan_dir <- system.file("stan", package = "EpiNow2")

test_that("stanli_model_code defines each function a model only declares", {
  for (model in models) {
    code <- strsplit(stanli_model_code(model, stan_dir), "\n")[[1]]
    original <- readLines(file.path(stan_dir, paste0(model, ".stan")))
    included <- grep("^#include functions/", code, value = TRUE)
    expect_equal(
      setdiff(grep("#include", code, value = TRUE), original),
      grep("^#include stanli/", code, value = TRUE)
    )
    added <- grep("^#include stanli/", code, value = TRUE)
    expected <- intersect(
      c("convolve.stan", "rt.stan", "infections.stan"),
      sub("^#include functions/", "", included)
    )
    expect_setequal(sub("^#include stanli/", "", added), expected)
    # the definitions follow the declarations inside the functions block
    if (length(added) > 0) {
      block_end <- which(code == "}")[1]
      expect_true(all(match(added, code) < block_end))
      expect_true(all(match(added, code) > max(match(included, code))))
    }
  }
})

test_that("stan_sampling_opts uses cmdstanr argument names for stanli", {
  opts <- stan_sampling_opts(
    cores = 2, warmup = 100, samples = 400, chains = 4,
    control = list(max_treedepth = 15), backend = "stanli", seed = 1
  )
  expect_equal(opts$parallel_chains, 2)
  expect_equal(opts$iter_warmup, 100)
  expect_equal(opts$iter_sampling, 100)
  expect_equal(opts$adapt_delta, 0.9)
  expect_equal(opts$max_treedepth, 15)
  expect_null(opts$iter)
  expect_null(opts$control)
})

test_that("stan_opts errors for stanli when stanli is not installed", {
  local_mocked_bindings(
    requireNamespace = function(package, ...) package != "stanli",
    .package = "base"
  )
  expect_error(stan_opts(backend = "stanli"), "stanli.+not installed")
})

test_that("stan_opts errors for stanli with approximate methods", {
  local_mocked_bindings(check_stanli_installed = function() invisible(TRUE))
  for (method in c("vb", "laplace", "pathfinder")) {
    expect_error(
      stan_opts(backend = "stanli", method = method), "sampling only"
    )
  }
  expect_equal(stan_opts(backend = "stanli")$backend, "stanli")
})

test_that("create_stan_args sets up fixed parameter runs for stanli", {
  local_mocked_bindings(check_stanli_installed = function() invisible(TRUE))
  stan <- stan_opts(backend = "stanli", chains = 1, samples = 1, warmup = 1)
  stan$object <- structure(list(), class = "epinow2_stanli_model")
  args <- create_stan_args(stan, fixed_param = TRUE, model = "dist_fit")
  expect_true(args$fixed_param)
  expect_null(args$adapt_delta)
  expect_null(args$max_treedepth)
})

# stanli -------------------------------------------------------------------

test_that("the stanli model matches the rstan model's log density", {
  skip_on_cran()
  skip_if_not(requireNamespace("stanli", quietly = TRUE) &&
    stanli::stanli_available())
  reported_cases <- EpiNow2::example_confirmed[1:30]
  fit_with <- function(backend) {
    suppressWarnings(estimate_infections(
      reported_cases,
      generation_time = gt_opts(example_generation_time),
      delays = delay_opts(example_incubation_period + example_reporting_delay),
      stan = stan_opts(
        backend = backend, chains = 1, warmup = 25, samples = 25, seed = 1
      ),
      verbose = FALSE
    ))
  }
  rstan_out <- fit_with("rstan")
  stanli_out <- fit_with("stanli")
  rstan_fit <- rstan_out$fit
  stanli_fit <- stanli_out$fit
  expect_s4_class(stanli_fit, "stanfit")
  expect_setequal(
    unique(get_samples(stanli_out)$variable),
    unique(get_samples(rstan_out)$variable)
  )

  # unconstrained draws from the rstan fit, evaluated by both models
  upars <- rstan::get_inits(rstan_fit)[[1]]
  upars <- rstan::unconstrain_pars(rstan_fit, upars)
  shifted <- upars + seq_along(upars) / (10 * length(upars))
  for (u in list(upars, shifted)) {
    expect_equal(
      rstan::log_prob(stanli_fit, u), rstan::log_prob(rstan_fit, u),
      tolerance = 1e-8
    )
    # The gradient is checked against finite differences of the log density
    # rather than against rstan's, which uses the C++ implementations
    h <- 1e-6
    fd <- vapply(seq_along(u), function(j) {
      e <- h * (seq_along(u) == j)
      (rstan::log_prob(stanli_fit, u + e) -
        rstan::log_prob(stanli_fit, u - e)) / (2 * h)
    }, numeric(1))
    expect_equal(
      as.numeric(rstan::grad_log_prob(stanli_fit, u)), fd,
      tolerance = 1e-5
    )
  }
})

test_that("estimate_infections, its summaries and forecasts work with stanli", {
  skip_on_cran()
  skip_if_not(requireNamespace("stanli", quietly = TRUE) &&
    stanli::stanli_available())
  reported_cases <- EpiNow2::example_confirmed[1:30]
  out <- suppressWarnings(estimate_infections(
    reported_cases,
    generation_time = gt_opts(example_generation_time),
    delays = delay_opts(example_incubation_period + example_reporting_delay),
    stan = stan_opts(
      backend = "stanli", chains = 2, warmup = 50, samples = 50, seed = 1
    ),
    verbose = FALSE
  ))
  samples <- get_samples(out)
  expect_true(nrow(samples) > 0)
  expect_true(all(c("R", "infections") %in% samples$variable))
  expect_equal(max(samples$sample), 50)
  expect_true(nrow(summary(out, type = "parameters")) > 0)
  expect_true(nrow(get_predictions(out)) > 0)

  sims <- forecast_infections(
    out, R = rep(1.2, 37), samples = 10, backend = "stanli"
  )
  expect_true(nrow(get_samples(sims)) > 0)
})

test_that("simulate_infections works with stanli", {
  skip_on_cran()
  skip_if_not(requireNamespace("stanli", quietly = TRUE) &&
    stanli::stanli_available())
  R <- data.frame(
    date = seq.Date(as.Date("2023-01-01"), length.out = 20, by = "day"),
    R = 1.2
  )
  sims <- simulate_infections(
    R = R, initial_infections = 100,
    generation_time = gt_opts(fix_parameters(example_generation_time)),
    delays = delay_opts(fix_parameters(example_incubation_period)),
    obs = obs_opts(family = "poisson"),
    backend = "stanli"
  )
  expect_equal(
    sort(unique(sims$variable)), c("infections", "reported_cases")
  )
  expect_true(all(is.finite(sims$value)))
})

test_that("estimate_secondary and forecast_secondary work with stanli", {
  skip_on_cran()
  skip_if_not(requireNamespace("stanli", quietly = TRUE) &&
    stanli::stanli_available())
  cases <- data.table::copy(example_confirmed)[1:40]
  cases[, primary := confirm]
  cases[, secondary := round(0.4 * data.table::shift(primary, 3, fill = 0))]
  inc <- suppressWarnings(estimate_secondary(
    cases[1:35],
    obs = obs_opts(week_effect = FALSE),
    stan = stan_opts(
      backend = "stanli", chains = 2, warmup = 50, samples = 50, seed = 1
    ),
    verbose = FALSE
  ))
  expect_true(nrow(get_samples(inc)) > 0)
  fc <- forecast_secondary(inc, cases[36:40, .(date, value = primary)],
    backend = "stanli", samples = 10
  )
  expect_true(nrow(fc$predictions) > 0)
})

stanli_args <- list(
  object = structure(list(), class = "epinow2_stanli_model"),
  method = "sampling", chains = 2
)

test_that("fit_model_with_nuts runs stanli chains one at a time with future", {
  calls <- withr::local_tempfile()
  local_mocked_bindings(stanli_sampling = function(...) {
    args <- list(...)
    cat(
      args$chains, args$parallel_chains, is.null(args$cores), "\n",
      file = calls, append = TRUE
    )
    NULL
  })
  expect_error(
    fit_model_with_nuts(
      c(stanli_args, parallel_chains = 2), future = TRUE, id = "stan"
    ),
    "all chains failed"
  )
  expect_identical(trimws(readLines(calls)), rep("1 1 TRUE", 2))
})

test_that("max_execution_time limits the elapsed time of parallel stanli chains", {
  skip_if_not(requireNamespace("stanli", quietly = TRUE) &&
    stanli::stanli_available())
  model <- stanli::stanli_model(
    code = "parameters { vector[20] x; } model { x ~ std_normal(); }"
  )
  sample <- function() {
    stanli::sample_model(
      model,
      chains = 4, parallel_chains = 4, warmup = 20000, samples = 20000,
      seed = 1, refresh = 0
    )
  }
  used <- system.time(draws <- sample())
  fit <- stanli::as_stanfit(draws)
  cpu <- used[["user.self"]] + used[["sys.self"]]
  skip_if(cpu < 3 * used[["elapsed"]], "the chains do not run in parallel")
  # Only the sampling is timed, so the limit compares like with like
  local_mocked_bindings(
    stanli_sampling = function(...) {
      sample()
      fit
    }
  )
  # Halfway between the elapsed and the CPU time of the chains: at least
  # twice the elapsed time, and well below the time if CPU time counted. A
  # stanli fit that reaches the limit ends the R session.
  max_time <- (cpu + used[["elapsed"]]) / 2
  expect_s4_class(
    fit_model_with_nuts(
      stanli_args,
      max_execution_time = max_time, id = "estimate_infections"
    ),
    "stanfit"
  )
})
