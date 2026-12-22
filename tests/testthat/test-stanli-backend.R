models <- c(
  "estimate_infections", "simulate_infections", "estimate_secondary",
  "simulate_secondary", "estimate_truncation", "estimate_dist", "dist_fit"
)
stan_dir <- system.file("stan", package = "EpiNow2")

skip_if_no_stanli <- function() {
  skip_on_cran()
  skip_if_not(requireNamespace("stanli", quietly = TRUE) &&
    stanli::stanli_available())
}

test_that("each function declared for C++ has a stanli definition", {
  declared <- list.files(file.path(stan_dir, "functions", "cpp"))
  expect_setequal(
    declared, c("convolve_with_rev_pmf.stan", "R_to_r.stan",
      "renewal_infections.stan")
  )
  for (file in declared) {
    name <- sub("\\.stan$", "", file)
    signature <- paste0(
      "(?m)^[A-Za-z_][][A-Za-z0-9_, ]*\\s+", name, "\\([^{};]*\\)\\s*"
    )
    declaration <- paste(
      readLines(file.path(stan_dir, "functions", "cpp", file)),
      collapse = "\n"
    )
    definition <- paste(
      readLines(file.path(stan_dir, "stanli", "functions", "cpp", file)),
      collapse = "\n"
    )
    expect_true(grepl(paste0(signature, ";"), declaration, perl = TRUE))
    expect_true(grepl(paste0(signature, "\\{"), definition, perl = TRUE))
  }
})

test_that("the stanli models build without warnings", {
  skip_if_no_stanli()
  for (model in models) {
    expect_no_warning(object <- epinow2_stanli_model(model))
    expect_s4_class(object, "stanli_stanmodel")
  }
})

test_that("stan_sampling_opts uses rstan argument names for stanli", {
  opts <- stan_sampling_opts(
    cores = 2, warmup = 100, samples = 400, chains = 4,
    control = list(max_treedepth = 15), backend = "stanli", seed = 1
  )
  expect_identical(
    opts,
    stan_sampling_opts(
      cores = 2, warmup = 100, samples = 400, chains = 4,
      control = list(max_treedepth = 15), backend = "rstan", seed = 1
    )
  )
  expect_equal(opts$iter, 200)
})

test_that("stan_opts errors for stanli when stanli is not installed", {
  local_mocked_bindings(
    requireNamespace = function(package, ...) package != "stanli",
    .package = "base"
  )
  expect_error(stan_opts(backend = "stanli"), "stanli.+not installed")
})

test_that("stan_opts errors for stanli with laplace and pathfinder", {
  local_mocked_bindings(check_stanli_installed = function() invisible(TRUE))
  for (method in c("laplace", "pathfinder")) {
    expect_error(
      stan_opts(backend = "stanli", method = method), "sampling.+vb.+only"
    )
  }
  expect_equal(stan_opts(backend = "stanli")$backend, "stanli")
  expect_equal(stan_opts(backend = "stanli", method = "vb")$backend, "stanli")
})

test_that("create_stan_args sets up fixed parameter runs for stanli", {
  local_mocked_bindings(check_stanli_installed = function() invisible(TRUE))
  stan <- stan_opts(backend = "stanli", chains = 1, samples = 1, warmup = 1)
  stan$object <- list()
  args <- create_stan_args(stan, fixed_param = TRUE, model = "dist_fit")
  expect_equal(args$algorithm, "Fixed_param")
})

# stanli -------------------------------------------------------------------

short_run <- function(backend, chains = 1, samples = 25) {
  stan_opts(
    backend = backend, chains = chains, warmup = 25, samples = samples,
    seed = 1
  )
}

fit_infections <- function(stan) {
  suppressWarnings(estimate_infections(
    EpiNow2::example_confirmed[1:30],
    generation_time = gt_opts(example_generation_time),
    delays = delay_opts(example_incubation_period + example_reporting_delay),
    stan = stan,
    verbose = FALSE
  ))
}

secondary_cases <- data.table::copy(example_confirmed)[1:40]
secondary_cases[, primary := confirm]
secondary_cases[, secondary := round(
  0.4 * data.table::shift(primary, 3, fill = 0)
)]

fit_secondary <- function(stan) {
  suppressWarnings(estimate_secondary(
    secondary_cases[1:35],
    obs = obs_opts(week_effect = FALSE),
    stan = stan,
    verbose = FALSE
  ))
}

delay_linelist <- data.frame(
  pdate_lwr = as.Date("2023-01-01") + rep(0:9, 5),
  sdate_lwr = as.Date("2023-01-01") + rep(0:9, 5) + rep(1:5, each = 10)
)

# The stanfit of each model that estimates parameters
model_fits <- list(
  estimate_infections = function(backend) {
    fit_infections(short_run(backend))$fit
  },
  estimate_secondary = function(backend) {
    fit_secondary(short_run(backend))$fit
  },
  estimate_truncation = function(backend) {
    suppressWarnings(estimate_truncation(
      example_truncated, stan = short_run(backend), verbose = FALSE
    ))$fit
  },
  estimate_dist = function(backend) {
    suppressWarnings(estimate_dist(
      delay_linelist, stan = short_run(backend), verbose = FALSE
    ))$fit
  },
  dist_fit = function(backend) {
    suppressWarnings(dist_fit(
      c(1.2, 2.5, 3.1, 4.7, 2.2, 6.3, 1.8, 3.9), samples = 25, chains = 1,
      dist = "lognormal", backend = backend
    ))
  }
)

expect_same_log_density <- function(stanli_fit, rstan_fit) {
  upars <- rstan::unconstrain_pars(rstan_fit, rstan::get_inits(rstan_fit)[[1]])
  shifted <- upars + seq_along(upars) / (10 * length(upars))
  # rstan drops the constant terms of sampling statements from log_prob() and
  # stanli keeps them, so the log densities agree up to a constant, which is
  # found at the first point.
  offset <- rstan::log_prob(stanli_fit, upars) -
    rstan::log_prob(rstan_fit, upars)
  for (u in list(upars, shifted)) {
    expect_equal(
      rstan::log_prob(stanli_fit, u) - offset, rstan::log_prob(rstan_fit, u),
      tolerance = 1e-8
    )
    # estimate_infections solves R_to_r() to a tolerance of 1e-3. rstan's C++
    # gradient is exact at the root and stanli's goes through the Newton
    # steps, so they agree only to about that tolerance.
    expect_equal(
      as.numeric(rstan::grad_log_prob(stanli_fit, u)),
      as.numeric(rstan::grad_log_prob(rstan_fit, u)),
      tolerance = 1e-2
    )
  }
}

for (model in names(model_fits)) {
  test_that(paste("the stanli", model, "model matches rstan"), {
    skip_if_no_stanli()
    rstan_fit <- model_fits[[model]]("rstan")
    stanli_fit <- model_fits[[model]]("stanli")
    expect_s4_class(stanli_fit, "stanfit")
    expect_same_log_density(stanli_fit, rstan_fit)
  })
}

test_that("estimate_infections, its summaries and forecasts work with stanli", {
  skip_if_no_stanli()
  out <- fit_infections(short_run("stanli", chains = 2, samples = 50))
  samples <- get_samples(out)
  expect_true(all(c("R", "infections") %in% samples$variable))
  expect_equal(max(samples$sample), 50)
  expect_true(nrow(summary(out, type = "parameters")) > 0)
  expect_true(nrow(get_predictions(out)) > 0)
  sims <- forecast_infections(
    out, R = rep(1.2, 37), samples = 10, backend = "stanli"
  )
  expect_true(nrow(get_samples(sims)) > 0)
})

test_that("estimate_infections works with stanli and vb", {
  skip_if_no_stanli()
  withr::local_seed(1)
  out <- fit_infections(
    stan_opts(backend = "stanli", method = "vb", samples = 50, seed = 1)
  )
  expect_s4_class(out$fit, "stanfit")
  expect_true(nrow(summary(out, type = "parameters")) > 0)
})

test_that("simulate_infections works with stanli", {
  skip_if_no_stanli()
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

test_that("forecast_secondary works with stanli", {
  skip_if_no_stanli()
  inc <- fit_secondary(short_run("stanli", chains = 2))
  fc <- forecast_secondary(
    inc, secondary_cases[36:40, .(date, value = primary)],
    backend = "stanli", samples = 10
  )
  expect_true(nrow(fc$predictions) > 0)
})

test_that("max_execution_time limits the elapsed time of parallel stanli chains", {
  skip_if_no_stanli()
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
    sampling = function(...) {
      sample()
      fit
    }
  )
  # Halfway between the elapsed and the CPU time of the chains: at least
  # twice the elapsed time, and well below the time if CPU time counted
  max_time <- (cpu + used[["elapsed"]]) / 2
  expect_s4_class(
    fit_model_with_nuts(
      list(
        object = structure(list(), class = "stanmodel"),
        method = "sampling", chains = 4
      ),
      max_execution_time = max_time, id = "estimate_infections"
    ),
    "stanfit"
  )
})

test_that("a stanli fit that reaches max_execution_time gives an error", {
  skip_if_no_stanli()
  model <- stanli::as_stanmodel(
    "parameters { vector[100] x; } model { x ~ std_normal(); }"
  )
  args <- list(
    object = model, method = "sampling", data = list(), chains = 2,
    iter = 2e6, warmup = 1e6, refresh = 0
  )
  expect_error(
    fit_model_with_nuts(
      args, max_execution_time = 1, id = "estimate_infections"
    ),
    "timed out or failed"
  )
  expect_error(
    suppressWarnings(fit_model_with_nuts(
      args, max_execution_time = 1, future = TRUE, id = "stan"
    )),
    "all chains failed"
  )
})
